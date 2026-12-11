#lang racket/base

;;; ir/chez.rkt — `ir-chez`, FHIRPath's Core IR compiled to machine code (docs/core-ir.md phase 8;
;;; docs/ir-optimization-plan.md, K).
;;;
;;; The closure back end's UNBOXED MODE (ir/closure.rkt) written as Racket code instead of closures:
;;; a loop, a step, a test, a comparison and a type test are written in place, each the form its
;;; closure runs, so that between them there is no call — the loop's item is a variable, a step
;;; reads the node's field where it stands, `= 'text'` compares where it stands. Everything else —
;;; an operation with no form of its own, a lazy operation, a sort, an aggregate, a selector, a
;;; repeat, and any subexpression past `current-split-size` — is NOT written: the code calls the
;;; closure ir-closure makes for that node (a constant). So there is one definition of every
;;; operation, and the code and the closures answer alike wherever one stands for the other.
;;;
;;; A program's code is one `(lambda (k …) (lambda (%f0 %e0) …))`, `eval`ed once in this module's
;;; namespace (the runtime it names is this module's imports) and applied to the constants that
;;; have no name (implementations, steps, literal values, closures). Racket CS compiles it to
;;; machine code. One Compiled (Coll Env -> Coll) is kept per IR node, for as long as the type
;;; registry is what it was.
;;;
;;; The rules, which are the closure back end's:
;;;   - writing never raises: what would raise does so when the code runs; nothing that reads the
;;;     input, the environment or the clock is computed ahead (a literal's value is, unless
;;;     computing it raises: then the code computes it each time);
;;;   - a value is an R: a Coll, or ONE item standing for the collection of it; which it is, is
;;;     tested where it is used;
;;;   - a loop body that may stand in the ITEM context (closure.rkt's `item-body?`) is written with
;;;     the item as its focus and the loop's Env; any other body gets a list of the item and an Env
;;;     for it (`proj-env`);
;;;   - a stopping loop (`any`, `find`) over a staged source (`pushed?`) takes the items stage by
;;;     stage, and every item is still produced after the answer is known (the reads are the same);
;;;   - each form written here for some shapes of its operands hands every other shape to the
;;;     catalogue's implementation, as its closure does.
;;;
;;; WHEN it is used: ir.rkt runs a program that holds a loop on its closures and has this module
;;; compile it once it has been evaluated `tier-threshold` times (compiling costs 0.5 to 5 ms; a
;;; loop's evaluation saves a few microseconds). FHIRPATH_EVALUATOR=ir-chez compiles every program
;;; at once (the tests' arms).

(require racket/match racket/list
         fhir/ir/ast fhir/ir/input
         (only-in fhir/model/node fhir? fhir-type)
         (only-in (submod fhir/model/node unchecked) fhir-ref)
         (only-in (submod fhir/model/registry unchecked) type-registry-generation)
         (submod "../error.rkt" unchecked)
         (submod "../environment.rkt" unchecked)
         (only-in (submod "../functions.rkt" unchecked) proj-env)
         (only-in "../runtime.rkt" lit->coll)
         (only-in (submod "../navigate.rkt" unchecked) no-field)
         (only-in (submod "../types.rkt" unchecked) known-type? item-of-type-tester item-is-tester leaf-node-type)
         (submod "closure.rkt" for-generator)
         "literal.rkt" "input.rkt" (only-in "closure.rkt" closure-supports?))

(provide chez-compile chez-supports? chez-code current-split-size loop-program?)

;; A Compiled is (Coll Env -> Coll), as ir-closure's.
;; A Code is an S-expression: Racket code over the variables a clause is given (its focus, an R, and
;; its environment) and the names this module imports; it is `eval`ed in this module's namespace.

(define protocol fhir-node-protocol)

;; the namespace generated code is `eval`ed in: this module's own
(define-namespace-anchor anchor)
(define code-namespace (namespace-anchor->namespace anchor))

;; current-split-size : (parameter Natural)   the IR nodes a subexpression may hold to be written in
;; place; a larger one runs as ir-closure's closure (Racket CS interprets a form above
;; PLT_CS_COMPILE_LIMIT, 10,000 terms, instead of compiling it; a node is some 30 to 100 terms here)
(define current-split-size (make-parameter 60))

;; compiled-nodes : (hash split-size -> (ephemeron hasheq Expr -> Compiled)), for the registry
;; generation it was made in
(define compiled-nodes (make-hasheqv))
(define compiled-generation -1)

;; chez-compile : Expr -> Compiled   memoised per node (and split size): the node's code, compiled
(define (chez-compile x)
  (define now (type-registry-generation))
  (unless (eqv? compiled-generation now)
    (hash-clear! compiled-nodes)
    (set! compiled-generation now))
  (define table (hash-ref! compiled-nodes (current-split-size) make-ephemeron-hasheq))
  (or (hash-ref table x #f)
      (let ([c (compile-code x)])
        (hash-set! table x c)
        c)))

;; compile-code : Expr -> Compiled   the program's code evaluated, then applied to its constants
(define (compile-code x)
  (define-values (code consts) (chez-code x))
  (define maker (parameterize ([current-namespace code-namespace]) (eval code)))
  (apply maker (map cdr consts)))

;; chez-code : Expr -> (values Code (listof (cons Symbol Value)))   the code of a node, as a maker
;; `(lambda (k …) (lambda (%f0 %e0) body))`, and the constants in order. The entry answers a Coll
;; (a Truth for a call of the truth op, as closure-compile hands one on).
(define (chez-code x)
  (define st (state '() 0))
  (define body (if (truth-call? x)
                   (gen-truth st x '%f0 '%e0 #f)
                   (coll-of st (gen-r st x '%f0 '%e0 #f))))
  (define consts (reverse (state-consts st)))
  (values `(lambda ,(map car consts) (lambda (%f0 %e0) ,body)) consts))

;; A State is (state consts n): the constants so far (newest first) and a counter of names.
(struct state (consts n) #:mutable)

;; fresh : State String -> Symbol   a name no other in the program has (a `%`, so no runtime name)
(define (fresh st prefix)
  (define n (state-n st))
  (set-state-n! st (add1 n))
  (string->symbol (format "%~a~a" prefix n)))

;; const : State Value -> Symbol   the name a constant is bound to
(define (const st v)
  (define k (fresh st "k"))
  (set-state-consts! st (cons (cons k v) (state-consts st)))
  k)

;; code-size : Code -> Natural   the conses in a piece of code (for the tests)
(define (code-size c) (if (pair? c) (+ 1 (code-size (car c)) (code-size (cdr c))) 0))

;; ir-size : Expr -> Natural   the nodes of a subtree
(define sizes (make-weak-hasheq))
(define (ir-size x)
  (or (hash-ref sizes x #f)
      (let ([n (add1 (for/sum ([c (in-list (children x))]) (ir-size c)))])
        (hash-set! sizes x n)
        n)))
;; children : Expr -> (listof Expr)
(define (children x)
  (match x
    [(ir-let bs body _) (append (map cdr bs) (list body))]
    [(ir-nav s _ _) (list s)]
    [(or (ir-call _ os _) (ir-lazy-call _ os _)) os]
    [(ir-if c t f _) (list c t f)]
    [(ir-each _ s _ b _) (list s b)]
    [(ir-sort s ks _) (cons s (map car ks))]
    [(ir-aggregate s _ b i _) (if i (list s b i) (list s b))]
    [(ir-new _ fs _) (map cdr fs)]
    [_ '()]))
;; simple? : Expr -> Boolean   a node whose code is a few terms whatever its program
(define (simple? x) (or (ir-lit? x) (ir-var? x) (ir-ext? x)))

;; loop-program? : Expr -> Boolean   does the expression hold a loop this module writes in place
;; (what ir.rkt's tier compiles: a program without one gains nothing here)
(define (loop-program? x)
  (match x
    [(ir-each kind _ _ _ _) #:when (memq kind '(map filter all exists any find)) #t]
    [_ (ormap loop-program? (children x))]))

;; ---- pieces of code -------------------------------------------------------------------------------
;; coll-of : State Code -> Code   an R as a Coll (closure.rkt's r->coll)
(define (coll-of st r)
  (define v (fresh st "v"))
  `(let ([,v ,r]) (if (or (pair? ,v) (null? ,v)) ,v (list ,v))))
;; single-of : State Symbol -> Code   the one item of the R a variable holds, else `none`
(define (single-of v) `(cond [(pair? ,v) (if (null? (cdr ,v)) (car ,v) none)] [(null? ,v) none] [else ,v]))
;; closure-call : State Expr Symbol Symbol Boolean -> Code   the node as ir-closure runs it
(define (closure-call st x f e item?) `(,(const st (compile-r/fresh x item?)) ,f ,e))

;; each-of : State Code (Symbol Symbol Symbol -> Code) Code -> Code   a loop over an R with ONE copy of
;; its body: `(step x rest again)` is the code for item x, where `(again)`'s code goes on to the
;; next item when there is one; `empty` the answer for no item
(define (each-of st r step empty #:index [index #f] #:accumulators [accs '()])
  (define s (fresh st "s")) (define x (fresh st "x")) (define rest (fresh st "rest")) (define loop (fresh st "loop"))
  `(let ([,s ,r])
     (if (null? ,s)
         ,empty
         (let ,loop ([,x (if (pair? ,s) (car ,s) ,s)] [,rest (if (pair? ,s) (cdr ,s) '())]
                     ,@(if index `([,index 0]) '())
                     ,@accs)
           ,(step x rest (lambda new-accs
                           `(,loop (car ,rest) (cdr ,rest) ,@(if index `((add1 ,index)) '()) ,@new-accs)))))))

;; ---- the generator --------------------------------------------------------------------------------
;; gen-r : State Expr Symbol Symbol Boolean -> Code   x's value, an R: its focus the variable f (an
;; R in the ENV context, the item in the ITEM context), its environment the variable e. The clauses
;; of closure.rkt's compile-r*.
(define (gen-r st x f e item?)
  (if (and (> (ir-size x) (current-split-size)) (not (simple? x)))
      (closure-call st x f e item?)
      (gen-node st x f e item?)))

(define (gen-node st x f e item?)
  (define (sub y) (gen-r st y f e item?))
  (match x
    [(ir-lit v _ _)
     (define lit (fhirpath-literal v))
     (define value (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll lit)))
     (if value (const st value) `(lit->coll ,(const st lit)))]
    [(ir-var '$focus _ _) f]
    [(ir-var '$this _ _) (if item? f `(env-this ,e))]
    [(ir-var '$index _ _) `(env-index ,e)]
    [(ir-var '$total _ _) `(env-total ,e)]
    [(ir-ext name _)
     `(or (env-lookup-external ,e ,(symbol->string name))
          (fp-error 'semantic ,(format "unknown environment variable %~a" name)))]
    [(ir-let '() body _)
     (cond [item? (sub body)]                                   ; an item body binds nothing
           [else (define e2 (fresh st "e"))
                 `(let ([,e2 (env-clone-vars ,e)]) ,(gen-r st body f e2 #f))])]
    [(ir-nav source s _) (gen-nav st source s f e item?)]
    [(ir-call op operands _)
     (or (gen-known-call st op operands sub e)
         (let ([names (for/list ([_ (in-list operands)]) (fresh st "a"))])
           `(let* ,(for/list ([n (in-list names)] [o (in-list operands)]) `[,n ,(coll-of st (sub o))])
              (,(const st (operation op)) ,e ,@names))))]
    [(ir-lazy-call 'fp.exists (list s) _) `(not (null? ,(sub s)))]
    [(ir-lazy-call (and op (or 'fp.op.and 'fp.op.or)) (list a b) _) (gen-logic st op a b f e item?)]
    [(ir-if c t el _) `(if ,(gen-truth st c f e item?) ,(sub t) ,(sub el))]
    [(ir-each kind source _ body _) #:when (memq kind '(map filter all exists any find))
     (gen-loop st kind source body f e item?)]
    ;; a variable that is none of the four, any other lazy operation, a repeat, a sort, an
    ;; aggregate, a selector, a let that binds: the closure
    [_ (closure-call st x f e item?)]))

;; gen-truth : State Expr Symbol Symbol Boolean -> Code   a test: a Truth
(define (gen-truth st x f e item?)
  (match x
    [(ir-call 'fp.is-true (list c) _)
     (define r (fresh st "r"))
     `(let ([,r ,(gen-r st c f e item?)])
        (cond [(eq? ,r #t) #t] [(eq? ,r #f) #f] [(null? ,r) #f]
              [else (,(const st (operation 'fp.is-true)) ,e ,(coll-of st r))]))]
    [_ (gen-r st x f e item?)]))

;; step-of : State Step Symbol Symbol -> Code   the step of the ONE item a variable holds: a field's
;; value read where it stands, the step's own procedure for a node that does not hold it and for
;; anything that is no node (which is what the procedure does first: navigate.rkt `navigator/item`)
(define (step-of st s proc x)
  (match s
    [(or (step-dyn name) (step-field name _ _))
     (define h (fresh st "h"))
     `(if (fhir? ,x)
          (let ([,h (fhir-ref ,x ',name no-field)]) (if (eq? ,h no-field) (,proc ,x) ,h))
          (,proc ,x))]
    [_ `(,proc ,x)]))

;; gen-nav : State Expr Step Symbol Symbol Boolean -> Code   closure.rkt's compile-nav-r
(define (gen-nav st source s f e item?)
  (define one (item-step s))
  (define of-focus? (match source [(ir-var '$focus _ _) #t] [_ #f]))
  (define src (if of-focus? f (gen-r st source f e item?)))
  (cond
    [(and one of-focus? item?) (step-of st s (const st one) f)]            ; the focus is one item
    [one
     (define proc (const st one))
     (define r (fresh st "r")) (define x (fresh st "x")) (define y (fresh st "y"))
     `(let ([,r ,src])
        (cond [(pair? ,r)
               (if (null? (cdr ,r))
                   (let ([,x (car ,r)]) ,(step-of st s proc x))
                   (append-map (lambda (,y) ,(coll-of st `(,proc ,y))) ,r))]
              [(null? ,r) '()]
              [else ,(step-of st s proc r)]))]
    [else `(,(const st ((input-protocol-step protocol) s)) ,(coll-of st src))]))

;; gen-known-call : State Symbol (listof Expr) (Expr -> Code) Symbol -> Code | #f   closure.rkt's
;; compile-known-call, form for form
(define (gen-known-call st op operands sub e)
  (define (impl) (const st (operation op)))
  (match* (op operands)
    [('fp.empty (list s)) `(null? ,(sub s))]
    [('fp.count (list s))
     (define r (fresh st "r"))
     `(let ([,r ,(sub s)]) (cond [(pair? ,r) (length ,r)] [(null? ,r) 0] [else 1]))]
    [('fp.not (list s))
     (define r (fresh st "r"))
     `(let ([,r ,(sub s)])
        (cond [(eq? ,r #t) #f] [(eq? ,r #f) #t] [(null? ,r) '()] [else (,(impl) ,e ,(coll-of st r))]))]
    [((or 'fp.op.= 'fp.op.!=) (or (list a (ir-lit (? string? text) _ _)) (list (ir-lit (? string? text) _ _) a)))
     (define lit (const st (list text)))
     (define lit-first? (not (eq? a (car operands))))
     (define equal-answer (eq? op 'fp.op.=))
     (define ra (fresh st "r")) (define x (fresh st "x"))
     `(let* ([,ra ,(sub a)] [,x (plain ,(single-of ra))])
        (cond [(string? ,x) (if (string=? ,x ,text) ,equal-answer ,(not equal-answer))]
              [(null? ,ra) '()]
              [else ,(if lit-first? `(,(impl) ,e ,lit ,(coll-of st ra)) `(,(impl) ,e ,(coll-of st ra) ,lit))]))]
    [((or 'fp.op.= 'fp.op.!=) (list a b))
     (define equal-answer (eq? op 'fp.op.=))
     (define ra (fresh st "r")) (define rb (fresh st "r")) (define x (fresh st "x")) (define y (fresh st "y"))
     `(let* ([,ra ,(sub a)] [,rb ,(sub b)] [,x (plain ,(single-of ra))] [,y (plain ,(single-of rb))])
        (cond [(and (string? ,x) (string? ,y)) (if (string=? ,x ,y) ,equal-answer ,(not equal-answer))]
              [(and (boolean? ,x) (boolean? ,y)) (if (eq? ,x ,y) ,equal-answer ,(not equal-answer))]
              [(or (null? ,ra) (null? ,rb)) '()]
              [else (,(impl) ,e ,(coll-of st ra) ,(coll-of st rb))]))]
    [((or 'fp.op.< 'fp.op.> 'fp.op.<= 'fp.op.>=) (list a b))
     (define holds (case op [(fp.op.<) '<] [(fp.op.>) '>] [(fp.op.<=) '<=] [else '>=]))
     (define ra (fresh st "r")) (define rb (fresh st "r")) (define x (fresh st "x")) (define y (fresh st "y"))
     `(let* ([,ra ,(sub a)] [,rb ,(sub b)] [,x (plain-integer ,(single-of ra))] [,y (plain-integer ,(single-of rb))])
        (if (and ,x ,y) (,holds ,x ,y) (,(impl) ,e ,(coll-of st ra) ,(coll-of st rb))))]
    [('fp.op.implies (list a b))
     (define ra (fresh st "r")) (define rb (fresh st "r"))
     `(let* ([,ra ,(sub a)] [,rb ,(sub b)])
        (if (and (boolean? ,ra) (boolean? ,rb)) (or (not ,ra) ,rb) (,(impl) ,e ,(coll-of st ra) ,(coll-of st rb))))]
    [((or 'fp.ofType/fast 'fp.op.as/fast) (list s (ir-lit (? symbol? t) _ _)))
     #:when (known-type? t)
     (define r (fresh st "r"))
     (define of-type (const st (item-of-type-tester t)))
     `(let ([,r ,(sub s)])
        (cond [(pair? ,r) (filter ,of-type ,r)] [(null? ,r) '()] [,(of-type-test st t of-type r) ,r] [else '()]))]
    [('fp.op.is/fast (list s (ir-lit (? symbol? t) _ _)))
     #:when (known-type? t)
     (define r (fresh st "r")) (define x (fresh st "x"))
     `(let* ([,r ,(sub s)] [,x ,(single-of r)])
        (cond [(null? ,r) '()]
              [(eq? ,x none) (,(impl) ,e ,r ,(const st (list t)))]
              [else (,(const st (item-is-tester t)) ,x)]))]
    [(_ _) #f]))

;; of-type-test : State Symbol Symbol Symbol -> Code   is the item a variable holds of the type: by
;; the node's type alone for a type nothing is built on (types.rkt `leaf-node-type`: what the
;; tester itself answers by), else the tester
(define (of-type-test st t tester x)
  (define leaf (leaf-node-type t))
  (if leaf
      `(if (fhir? ,x) (eq? (fhir-type ,x) ',leaf) (,tester ,x))
      `(,tester ,x)))

;; gen-logic : State Symbol Expr Expr Symbol Symbol Boolean -> Code   closure.rkt's compile-logic
(define (gen-logic st op a b f e item?)
  (define deciding (eq? op 'fp.op.or))
  (define impl (const st (operation op)))
  (define lv (fresh st "l")) (define rv (fresh st "r"))
  `(let ([,lv ,(gen-r st a f e item?)])
     (cond [(eq? ,lv ,deciding) ,deciding]
           [(boolean? ,lv)
            (let ([,rv ,(gen-r st b f e item?)])
              (if (or (boolean? ,rv) (null? ,rv))
                  ,rv
                  (,impl (list (done (list ,lv)) (done ,(coll-of st rv))) '() ,e ev-r)))]
           ;; the right operand as the implementation will ask for it: its closure
           [else (,impl (list (done ,(coll-of st lv)) ,(const st (compile-r/fresh b item?))) ,f ,e ev-r)])))

;; gen-loop : State Kind Expr Expr Symbol Symbol Boolean -> Code   closure.rkt's compile-loop
(define (gen-loop st kind source body f e item?)
  (define test? (memq kind '(filter all exists any find)))
  (define item-body (item-body? body))
  (define i (and (not item-body) (fresh st "i")))
  ;; at : Symbol -> Code   the body for the item a variable holds (at position i when it needs one)
  (define (at x)
    (cond [item-body (if test? (gen-truth st body x e #t) (gen-r st body x e #t))]
          [else
           (define c2 (fresh st "c")) (define e2 (fresh st "e"))
           `(let* ([,c2 (list ,x)] [,e2 (proj-env ,e ,x ,i)])
              ,(if (truth-call? body) (gen-truth st body c2 e2 #f) (coll-of st (gen-r st body c2 e2 #f))))]))
  (cond
    [(and (memq kind '(any find)) (pushed? source)) (gen-stopping st kind source at i f e item?)]
    [else
     (define src (gen-r st source f e item?))
     (define (more? rest) `(pair? ,rest))
     (case kind
       [(map)
        (define acc (fresh st "acc"))
        (each-of st src #:index i #:accumulators `([,acc '()])
                 (lambda (x rest again)
                   (define v (fresh st "v"))
                   `(let ([,v (cons ,(coll-of st (at x)) ,acc)])
                      (if ,(more? rest) ,(again v) (apply append (reverse ,v)))))
                 ''())]
       [(filter)
        (define acc (fresh st "acc"))
        (each-of st src #:index i #:accumulators `([,acc '()])
                 (lambda (x rest again)
                   (define v (fresh st "v"))
                   `(let ([,v (if ,(at x) (cons ,x ,acc) ,acc)])
                      (if ,(more? rest) ,(again v) (reverse ,v))))
                 ''())]
       [(all)
        (each-of st src #:index i (lambda (x rest again) `(and ,(at x) (or (not ,(more? rest)) ,(again)))) #t)]
       [(exists)                                                 ; every item tested
        (define found (fresh st "found"))
        (each-of st src #:index i #:accumulators `([,found #f])
                 (lambda (x rest again)
                   (define v (fresh st "v"))
                   `(let ([,v (or ,(at x) ,found)]) (if ,(more? rest) ,(again v) ,v)))
                 #f)]
       [(any)
        (each-of st src #:index i (lambda (x rest again) `(or ,(at x) (and ,(more? rest) ,(again)))) #f)]
       [(find)
        (each-of st src #:index i (lambda (x rest again) `(if ,(at x) (list ,x) (if ,(more? rest) ,(again) '()))) ''())])]))

;; gen-stopping : … -> Code   closure.rkt's stopping-loop over r-stages: every item of the source
;; is produced, stage by stage with no list between the stages, and tested until one holds
(define (gen-stopping st kind source at i f e item?)
  (define found (fresh st "found"))
  (define n (or i (fresh st "i")))
  ;; produce : Expr (Symbol -> Code) -> Code   `consume`'s code run for each item of x, in order
  (define (produce x consume)
    (define (for-each-of r)
      (each-of st r (lambda (y rest again) `(begin ,(consume y) (when (pair? ,rest) ,(again)))) '(void)))
    (match (stage-of x)
      [(list 'step src s)
       (define proc (const st (item-step s)))
       (produce src (lambda (it) (for-each-of (step-of st s proc it))))]
      [(list 'of-type src t)
       (define tester (const st (item-of-type-tester t)))
       (produce src (lambda (it) `(when ,(of-type-test st t tester it) ,(consume it))))]
      [#f (for-each-of (gen-r st x f e item?))]))
  `(let ([,found #f] [,n 0])
     ,(produce source
               (lambda (x)
                 `(unless ,found
                    (when ,(at x) (set! ,found ,(if (eq? kind 'any) #t `(list ,x))))
                    (set! ,n (add1 ,n)))))
     ,(if (eq? kind 'any) found `(or ,found '()))))

;; chez-supports? : Program -> Boolean   what ir-closure supports
(define (chez-supports? p) (closure-supports? p))

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fhir/model/node fhir)
           (only-in "../environment.rkt" make-env) (only-in "catalogue.rkt")
           (only-in "closure.rkt" closure-compile))
  (define pat (fhir 'Patient (hasheq 'gender "male" 'active #t
                                     'name (list (fhir 'HumanName (hasheq 'family "Ng" 'given (list "Ann" "Bo")))
                                                 (fhir 'HumanName (hasheq 'family "Li"))))))
  (define (run c x) (with-handlers ([exn:fail? exn-message]) ((c x) (list pat) (make-env (list pat)))))
  (define (lit v t) (ir-lit v (ty-system t) #f))
  (define focus (ir-var '$focus 0 #f))
  (define (truth x) (ir-call 'fp.is-true (list x) #f))
  (define (nav src name) (ir-nav src (step-dyn name) #f))
  (define boom (ir-call 'fp.fail (list (lit 'semantic 'String) (lit "boom" 'String)) #f))
  ;; the code answers what the closures answer, form by form
  (define programs
    (list (lit 3 'Integer)
          (ir-call 'fp.op.+ (list (lit 1 'Integer) (lit 2 'Integer)) #f)
          (ir-call 'fp.count (list (nav (nav focus 'name) 'given)) #f)
          (ir-call 'fp.empty (list (nav focus 'photo)) #f)
          (ir-call 'fp.not (list (nav focus 'active)) #f)
          (ir-call 'fp.op.= (list (nav focus 'gender) (lit "male" 'String)) #f)
          (ir-call 'fp.op.!= (list (lit "male" 'String) (nav focus 'gender)) #f)
          (ir-call 'fp.op.= (list (nav focus 'photo) (lit "x" 'String)) #f)
          (ir-call 'fp.op.= (list (nav focus 'gender) (nav focus 'gender)) #f)
          (ir-call 'fp.op.< (list (lit 1 'Integer) (lit 2 'Integer)) #f)
          (ir-call 'fp.op.implies (list (nav focus 'active) (nav focus 'active)) #f)
          (ir-lazy-call 'fp.exists (list (nav focus 'name)) #f)
          (ir-lazy-call 'fp.op.and (list (nav focus 'active) (nav focus 'active)) #f)
          (ir-lazy-call 'fp.op.or (list (nav focus 'photo) (nav focus 'gender)) #f)
          (ir-if (truth (lit #t 'Boolean)) (lit 1 'Integer) boom #f)
          (ir-if (truth (lit #f 'Boolean)) (lit 1 'Integer) boom #f)
          (ir-call 'fp.ofType/fast (list focus (lit 'Patient 'String)) #f)
          (ir-call 'fp.ofType/fast (list (nav focus 'name) (lit 'Patient 'String)) #f)
          (ir-call 'fp.op.is/fast (list focus (lit 'Patient 'String)) #f)
          ;; the loops, a body in the ITEM context and one that reads $index (the ENV context)
          (ir-each 'map (nav focus 'name) '$this (nav focus 'given) #f)
          (ir-each 'filter (nav focus 'name) '$this (truth (ir-lazy-call 'fp.exists (list (nav focus 'given)) #f)) #f)
          (ir-each 'all (nav focus 'name) '$this (truth (ir-lazy-call 'fp.exists (list (nav focus 'given)) #f)) #f)
          (ir-each 'exists (nav focus 'name) '$this (truth (ir-lazy-call 'fp.exists (list (nav focus 'given)) #f)) #f)
          (ir-each 'any (nav focus 'name) '$this (truth (ir-call 'fp.op.= (list (nav focus 'family) (lit "Li" 'String)) #f)) #f)
          (ir-each 'find (nav focus 'name) '$this (truth (ir-call 'fp.op.= (list (nav focus 'family) (lit "Li" 'String)) #f)) #f)
          (ir-each 'find (nav (nav focus 'name) 'given) '$this (truth (ir-call 'fp.op.= (list focus (lit "Bo" 'String)) #f)) #f)
          (ir-each 'any (ir-call 'fp.ofType/fast (list (nav focus 'name) (lit 'HumanName 'String)) #f) '$this
                   (truth (ir-call 'fp.op.= (list (nav focus 'family) (lit "Li" 'String)) #f)) #f)
          (ir-each 'filter (nav focus 'name) '$this (truth (ir-call 'fp.op.= (list (ir-var '$index 1 #f) (lit 1 'Integer)) #f)) #f)
          (ir-each 'map (nav focus 'name) '$this (ir-var '$index 1 #f) #f)
          (ir-each 'map (nav focus 'photo) '$this (nav focus 'given) #f)
          (ir-each 'all (nav focus 'photo) '$this (truth (lit #f 'Boolean)) #f)
          (ir-each 'map focus '$this boom #f)))
  (for ([x (in-list programs)])
    (check-equal? (run chez-compile x) (run closure-compile x) (format "~s" x)))
  ;; an error literal raises when it runs, each time; the unreached branch raises nothing
  (check-equal? (run chez-compile (ir-if (truth (lit #t 'Boolean)) (lit 1 'Integer) boom #f)) '(1))
  (check-regexp-match #rx"boom" (run chez-compile (ir-if (truth (lit #f 'Boolean)) (lit 1 'Integer) boom #f)))
  ;; the code of a node is one maker: its constants named, nothing of the data computed ahead
  (define-values (code consts) (chez-code (ir-call 'fp.op.+ (list (lit 1 'Integer) (lit 2 'Integer)) #f)))
  (check-equal? (car code) 'lambda)
  (check-equal? (length consts) 3)
  ;; a subexpression past the split size is not written: it runs as its closure, the answer the same
  (define deep (for/fold ([x (lit 0 'Integer)]) ([_ (in-range 30)]) (ir-call 'fp.op.+ (list x (lit 1 'Integer)) #f)))
  (check-equal? (parameterize ([current-split-size 4]) (run chez-compile deep)) '(30))
  (define-values (split-code split-consts) (parameterize ([current-split-size 4]) (chez-code deep)))
  (check-true (< (code-size split-code) 60))
  (check-equal? (run chez-compile deep) '(30))
  (for ([x (in-list programs)])
    (check-equal? (parameterize ([current-split-size 1]) (run chez-compile x)) (run closure-compile x) (format "split ~s" x)))
  ;; compiled once per node
  (check-eq? (chez-compile deep) (chez-compile deep))
  ;; which programs the tier compiles
  (check-true (loop-program? (ir-call 'fp.count (list (ir-each 'filter focus '$this (truth (lit #t 'Boolean)) #f)) #f)))
  (check-false (loop-program? (nav focus 'name)))
  (check-false (loop-program? (ir-each 'repeat focus '$this focus #f))))
