#lang racket/base

;;; ir/chez.rkt — `ir-chez`, FHIRPath's Core IR compiled to machine code (docs/core-ir.md phase 8).
;;;
;;; ir-closure's recursion (ir/closure.rkt) writing Racket code instead of closures: each clause
;;; does what depends only on the program while it writes (the operation's implementation, a
;;; literal's value, a step's navigation procedure, the truth test), and the code it writes does
;;; what depends on the data. A program's code is one `(lambda (k …) (lambda (coll e) …))`, `eval`ed
;;; once in this module's namespace (so the runtime it names — the environment's accessors,
;;; proj-env, sort, the loops — is known to the compiler, struct accessors inlined) and applied to
;;; the constants that have no name (implementations, navigators, literal values). Racket CS
;;; compiles it to machine code. One Compiled (Coll Env -> Coll) is kept per IR node, as
;;; ir-closure keeps its closures, for as long as the type registry is what it was.
;;;
;;; The rules that keep it equal to ir-closure and ir-tree:
;;;   - writing never raises: what would raise does so when the code runs (an unreached branch
;;;     raises nothing); nothing that reads the input, the environment or the clock is computed
;;;     ahead (a literal's value is, unless computing it raises: then the code computes it again,
;;;     each time, as ir-closure does);
;;;   - operands are evaluated in order, left to right, each before the operation (a let*), and an
;;;     operation is the same procedure ir-closure calls (`operation-for 'ir-closure`);
;;;   - a loop is the same `for` form ir-tree and ir-closure use (it expands to a named let), its
;;;     body run with the item as the focus and $this and its position as $index;
;;;   - a lazy operation, a repeat, a sort's keys and a selector's elements are handed procedures
;;;     (Operand : Coll Env -> Coll) and the evaluator `run-operand`, as ir-closure hands closures:
;;;     each such procedure is generated code, written once beside the program's entry (it closes
;;;     over no data);
;;;   - a variable is found by its register (FHIRPath's four), never by name; a program that binds
;;;     another name (an ir-let with bindings) is not supported here (`chez-supports?`) and runs on
;;;     the reference.
;;; A subtree whose code would be large is compiled on its own and called as a constant
;;; (`split-size`): Racket CS interprets a form above PLT_CS_COMPILE_LIMIT (10,000 terms) instead
;;; of compiling it.

(require racket/match racket/list
         fhir/ir/ast fhir/ir/input
         (only-in fhir/ir/backend operation-for)
         (only-in fhir/model/registry type-registry-generation)
         (submod "../error.rkt" unchecked)
         (submod "../environment.rkt" unchecked)
         (only-in (submod "../functions.rkt" unchecked) proj-env repeat-proj repeat-all sys-cmp keys-cmp/dirs)
         (only-in "../runtime.rkt" lit->coll new-instance*)
         "literal.rkt" "input.rkt" (only-in "tree.rkt" supports-on?))

(provide chez-compile chez-supports? chez-code current-split-size)

;; A Compiled is (Coll Env -> Coll), as ir-closure's.
;; A Code is an S-expression: Racket code over the variables a clause is given (its focus and its
;; environment) and the names below; it is `eval`ed in this module's namespace.
;; A Consts is (mutable) what a program's code is applied to: a list of (cons Symbol Value), the
;; newest first, each Value bound to its Symbol around the code.

(define protocol fhir-node-protocol)

;; the namespace generated code is `eval`ed in: this module's own (racket/base, the runtime above)
(define-namespace-anchor anchor)
(define code-namespace (namespace-anchor->namespace anchor))

;; run-operand : Compiled Coll Env -> Coll   the Evaluator a lazy operation is handed (a generated
;; procedure runs itself)
(define (run-operand c coll e) (c coll e))

;; current-split-size : (parameter Natural)   the IR nodes a node's operands may hold in its code;
;; above it the node is compiled on its own and called as a constant (a node is ~10-20 terms)
(define current-split-size (make-parameter 150))

;; compiled-nodes : (hash split-size -> (ephemeron hasheq Expr -> Compiled)), for the registry
;; generation it was made in (a node's code depends on the split size in force)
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

;; chez-code : Expr -> (values Code (listof (cons Symbol Value)))   the code of a node, as a maker:
;; `(lambda (k …) (let* (operand …) (lambda (%c0 %e0) body)))`, and the constants in order
(define (chez-code x)
  (define st (state '() '() 0))
  (define body (gen-node st x '%c0 '%e0))
  (define consts (reverse (state-consts st)))
  (values `(lambda ,(map car consts)
             (let* ,(reverse (state-operands st))
               (lambda (%c0 %e0) ,body)))
          consts))

;; A State is (state consts operands n): the constants so far (newest first), the operand
;; procedures written beside the entry (newest first, each `[name code]`), and a counter of names.
(struct state (consts operands n) #:mutable)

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

;; operand : State Expr -> Symbol   the name of a generated procedure (Coll Env -> Coll) running x,
;; written once beside the entry
(define (operand st x)
  (define c (fresh st "c")) (define e (fresh st "e"))
  (define name (fresh st "p"))
  (define body (gen st x c e))
  (set-state-operands! st (cons `[,name (lambda (,c ,e) ,body)] (state-operands st)))
  name)

;; operation : Symbol -> Procedure   the implementation ir-closure calls (its own, else the
;; reference's), or one that raises when it runs: generated code calls the same procedures
(define (operation op)
  (or (operation-for 'ir-closure op)
      (lambda _ (fp-error 'semantic (format "no implementation of ~a" op)))))

;; code-size : Code -> Natural   the conses in a piece of code (for the tests)
(define (code-size c) (if (pair? c) (+ 1 (code-size (car c)) (code-size (cdr c))) 0))

;; ir-size : Expr -> Natural   the nodes of a subtree's code: a subexpression that is split
;; off counts as one (its code is a call of a constant); remembered per node and split size
(define sizes (make-weak-hasheq))                 ; Expr -> (cons split-size Natural)
(define (ir-size x)
  (define limit (current-split-size))
  (define known (hash-ref sizes x #f))
  (if (and known (eqv? (car known) limit))
      (cdr known)
      (let ([n (add1 (for/sum ([y (in-list (children x))]) (let ([m (ir-size y)]) (if (split? y m) 1 m))))])
        (hash-set! sizes x (cons limit n))
        n)))
;; split? : Expr Natural -> Boolean   is a subexpression of this size compiled on its own?
(define (split? x size) (and (> size (current-split-size)) (not (simple? x))))
;; simple? : Expr -> Boolean   a node whose code is a few terms whatever its program
(define (simple? x) (or (ir-lit? x) (ir-var? x) (ir-ext? x)))

;; children : Expr -> (listof Expr)   the subexpressions a node's code holds in place
(define (children x)
  (match x
    [(ir-let _ body _) (list body)]
    [(ir-nav s _ _) (list s)]
    [(or (ir-call _ os _) (ir-lazy-call _ os _)) os]
    [(ir-if c t f _) (list c t f)]
    [(ir-each _ s _ b _) (list s b)]
    [(ir-sort s ks _) (cons s (map car ks))]
    [(ir-aggregate s _ b i _) (if i (list s b i) (list s b))]
    [(ir-new _ fs _) (map cdr fs)]
    [_ '()]))

;; gen : State Expr Symbol Symbol -> Code   x's code, its focus the variable c and its environment
;; the variable e; a subexpression of more than `current-split-size` nodes is compiled on its own
;; (a program of its own, kept per node: its code is written once) and called as a constant
(define (gen st x c e)
  (if (split? x (ir-size x))
      `(,(const st (chez-compile x)) ,c ,e)
      (gen-node st x c e)))

;; gen-node : State Expr Symbol Symbol -> Code   the clauses of ir/closure.rkt's compile-node
(define (gen-node st x c e)
  (match x
    [(ir-lit v _ _)
     (define lit (fhirpath-literal v))
     ;; a literal that is an error (@1940-02-30) raises when it runs, each time
     (define value (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll lit)))
     (if value (const st value) `(lit->coll ,(const st lit)))]
    [(ir-var '$focus _ _) c]
    [(ir-var '$this _ _) `(env-this ,e)]
    [(ir-var '$index _ _) `(list (env-index ,e))]
    [(ir-var '$total _ _) `(env-total ,e)]
    [(ir-var name _ _) `(fp-error 'semantic ,(format "ir-closure keeps no variable ~a" name))]
    [(ir-ext name _)
     `(or (env-lookup-external ,e ,(symbol->string name))
          (fp-error 'semantic ,(format "unknown environment variable %~a" name)))]
    [(ir-let '() body _)
     (define e2 (fresh st "e"))
     `(let ([,e2 (env-clone-vars ,e)]) ,(gen st body c e2))]
    [(ir-let _ _ _) `(fp-error 'semantic "ir-closure does not bind names: run this on ir-tree")]
    [(ir-nav source s _)
     `(,(const st ((input-protocol-step protocol) s)) ,(gen st source c e))]
    [(ir-call op operands _) (gen-call st (const st (operation op)) operands c e)]
    [(ir-lazy-call op operands _)
     (define ops (fresh st "ops"))
     (define names (for/list ([o (in-list operands)]) (operand st o)))
     (set-state-operands! st (cons `[,ops (list ,@names)] (state-operands st)))
     `(,(const st (operation op)) ,ops ,c ,e run-operand)]
    [(ir-if t then else _)                                     ; t is a Truth (the truth rule)
     `(if ,(gen st t c e) ,(gen st then c e) ,(gen st else c e))]
    [(ir-each kind source _ body _) (gen-each st kind source body c e)]
    [(ir-sort source keys _)
     (define s (gen st source c e))
     (cond [(null? keys) `(sort ,s (lambda (x y) (< (sys-cmp x y) 0)))]
           [else
            (define ks (fresh st "keys"))
            (define pairs (for/list ([k (in-list keys)]) `(cons ,(operand st (car k)) ,(eq? (cdr k) 'desc))))
            (set-state-operands! st (cons `[,ks (list ,@pairs)] (state-operands st)))
            `(sort ,s (lambda (x y) (< (keys-cmp/dirs ,ks x y ,e run-operand) 0)))])]
    [(ir-aggregate source _ body init _)
     (define s (fresh st "s")) (define x (fresh st "x")) (define i (fresh st "i"))
     (define total (fresh st "total")) (define c2 (fresh st "c")) (define e2 (fresh st "e"))
     `(let* ([,s ,(gen st source c e)]
             [,total ,(if init (gen st init s e) ''())])
        (for/fold ([,total ,total]) ([,x (in-list ,s)] [,i (in-naturals)])
          (let* ([,c2 (list ,x)] [,e2 (env-with-total (proj-env ,e ,x ,i) ,total)])
            ,(gen st body c2 e2))))]
    [(ir-new type fields _)
     (define fs (fresh st "fields"))
     (define pairs (for/list ([f (in-list fields)]) `(cons ',(car f) ,(operand st (cdr f)))))
     (set-state-operands! st (cons `[,fs (list ,@pairs)] (state-operands st)))
     `(new-instance* ',type ,fs ,c ,e)]
    [_ `(fp-error 'semantic ,(format "ir-closure cannot run ~s" x))]))

;; gen-call : State Symbol (listof Expr) Symbol Symbol -> Code   the operands in order, then the
;; implementation
(define (gen-call st impl operands c e)
  (define names (for/list ([_ (in-list operands)]) (fresh st "a")))
  `(let* ,(for/list ([n (in-list names)] [o (in-list operands)]) `[,n ,(gen st o c e)])
     (,impl ,e ,@names)))

;; gen-each : State Kind Expr Expr Symbol Symbol -> Code   ir-closure's loops, the body written in
;; place; a test kind's body is a Truth
(define (gen-each st kind source body c e)
  (define s (fresh st "s")) (define x (fresh st "x")) (define i (fresh st "i"))
  (define c2 (fresh st "c")) (define e2 (fresh st "e"))
  ;; run : the body over item x at position i
  (define run `(let* ([,c2 (list ,x)] [,e2 (proj-env ,e ,x ,i)]) ,(gen st body c2 e2)))
  (define (over loop) `(let ([,s ,(gen st source c e)]) ,loop))
  (case kind
    [(map) (over `(append* (for/list ([,x (in-list ,s)] [,i (in-naturals)]) ,run)))]
    [(filter) (over `(for/list ([,x (in-list ,s)] [,i (in-naturals)] #:when ,run) ,x))]
    [(all) (over `(list (for/and ([,x (in-list ,s)] [,i (in-naturals)]) ,run)))]
    [(exists) (over `(list (pair? (for/list ([,x (in-list ,s)] [,i (in-naturals)] #:when ,run) ,x))))]
    [(any) (over `(list (for/or ([,x (in-list ,s)] [,i (in-naturals)]) ,run)))]
    [(find) (over `(or (for/first ([,x (in-list ,s)] [,i (in-naturals)] #:when ,run) (list ,x)) '()))]
    [(repeat) `(repeat-proj ,(gen st source c e) ,(operand st body) ,e run-operand)]
    [(repeat-all) `(repeat-all ,(gen st source c e) ,(operand st body) ,e run-operand)]
    [else `(fp-error 'semantic ,(format "no loop of kind ~a" kind))]))

;; chez-supports? : Program -> Boolean   what ir-closure supports (every operation implemented for
;; it, or by the reference: operation-for), without a let that binds names
(define (chez-supports? p)
  (and (supports-on? 'ir-closure p)
       (let no-bindings? ([x (expr-program-expr p)])
         (match x
           [(ir-let bs body _) (and (null? bs) (no-bindings? body))]
           [(ir-nav s _ _) (no-bindings? s)]
           [(or (ir-call _ os _) (ir-lazy-call _ os _)) (andmap no-bindings? os)]
           [(ir-if c t f _) (and (no-bindings? c) (no-bindings? t) (no-bindings? f))]
           [(ir-each _ s _ b _) (and (no-bindings? s) (no-bindings? b))]
           [(ir-sort s ks _) (and (no-bindings? s) (andmap (lambda (k) (no-bindings? (car k))) ks))]
           [(ir-aggregate s _ b i _) (and (no-bindings? s) (no-bindings? b) (or (not i) (no-bindings? i)))]
           [(ir-new _ fs _) (andmap (lambda (f) (no-bindings? (cdr f))) fs)]
           [_ #t]))))

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fhir/model/node fhir)
           (only-in "../environment.rkt" make-env) (only-in "catalogue.rkt"))
  (define pat (fhir 'Patient (hasheq 'gender "male" 'name (list (fhir 'HumanName (hasheq 'given (list "Ann" "Bo")))))))
  (define (run x) (with-handlers ([exn:fail? exn-message]) ((chez-compile x) (list pat) (make-env (list pat)))))
  (define (lit v t) (ir-lit v (ty-system t) #f))
  (define focus (ir-var '$focus 0 #f))
  ;; a literal; an error literal raises when it runs, each time
  (check-equal? (run (lit 3 'Integer)) '(3))
  ;; a call: its operands in order, then the operation
  (check-equal? (run (ir-call 'fp.op.+ (list (lit 1 'Integer) (lit 2 'Integer)) #f)) '(3))
  (check-equal? (run (ir-call 'fp.count (list focus) #f)) '(1))
  ;; an if over a Truth
  (define (truth b) (ir-call 'fp.is-true (list (lit b 'Boolean)) #f))
  (check-equal? (run (ir-if (truth #t) (lit 1 'Integer) (lit 2 'Integer) #f)) '(1))
  (check-equal? (run (ir-if (truth #f) (lit 1 'Integer) (lit 2 'Integer) #f)) '(2))
  ;; the unreached branch raises nothing; the reached one raises as it runs
  (define boom (ir-call 'fp.fail (list (lit 'semantic 'String) (lit "boom" 'String)) #f))
  (check-equal? (run (ir-if (truth #t) (lit 1 'Integer) boom #f)) '(1))
  (check-regexp-match #rx"boom" (run (ir-if (truth #f) (lit 1 'Integer) boom #f)))
  ;; the code of a node is one maker: its constants named, nothing of the data computed ahead
  (define-values (code consts) (chez-code (ir-call 'fp.op.+ (list (lit 1 'Integer) (lit 2 'Integer)) #f)))
  (check-equal? (car code) 'lambda)
  (check-equal? (length consts) 3)
  ;; a subtree over the split size is compiled on its own and called as a constant
  (define deep (for/fold ([x (lit 0 'Integer)]) ([_ (in-range 30)]) (ir-call 'fp.op.+ (list x (lit 1 'Integer)) #f)))
  (define deep2 (for/fold ([x (lit 0 'Integer)]) ([_ (in-range 30)]) (ir-call 'fp.op.+ (list x (lit 1 'Integer)) #f)))
  (check-equal? (parameterize ([current-split-size 4]) (run deep2)) '(30))
  (define-values (split-code split-consts) (parameterize ([current-split-size 4]) (chez-code deep2)))
  (check-true (< (code-size split-code) 60))
  (check-equal? (run deep) '(30))
  ;; compiled once per node
  (check-eq? (chez-compile deep) (chez-compile deep)))
