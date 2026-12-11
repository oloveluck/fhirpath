#lang racket/base

;;; ir/closure.rkt — `ir-closure`, FHIRPath's Core IR compiled to closures.
;;;
;;; Two ways to compile, one answer: `compile-node` (every value a list, an environment for every
;;; item of a loop: the definition, what FHIRPATH_EXPERIMENT_OFF=UNBOXED runs) and the UNBOXED MODE
;;; below it (`compile-r`: a value of one item stands as the item, a loop body that needs no
;;; environment gets none), which is what `closure-compile` uses.
;;;
;;; The same recursion as ir-tree (ir/tree.rkt), each clause doing everything that depends only on
;;; the program BEFORE it returns its closure (a staged interpreter: the operation's implementation
;;; and the shape of its call, a literal's value, a variable's register, a step's navigation
;;; procedure, the truth test), the closure doing only what depends on the data. A later back end
;;; that emits code instead of closures is this function with each closure written as syntax.
;;; A Compiled is (Coll Env -> Coll); one is kept per IR node (an ephemeron table, emptied when the
;;; type registry moves: a step's plan rests on it).
;;; The rules that keep it equal to ir-tree, as eval.rkt's closure compiler keeps to its walker:
;;; compiling never raises (what would raise does so when its closure runs: an unreached branch
;;; raises nothing), and nothing that reads the input, the environment or the clock is computed
;;; ahead. A variable is found by its register, chosen when compiling (FHIRPath's four: the focus,
;;; $this, $index, $total), never looked up by name; a program that binds another name (an ir-let
;;; with bindings) is not supported here and runs on ir-tree.

(require racket/match racket/list
         fhir/ir/ast fhir/ir/input
         (only-in fhir/ir/backend operation-for)
         (only-in (submod fhir/model/registry unchecked) type-registry-generation)
         (submod "../error.rkt" unchecked)
         (submod "../environment.rkt" unchecked)
         (only-in (submod "../functions.rkt" unchecked) proj-env repeat-proj repeat-all sys-cmp keys-cmp/dirs)
         (only-in "../runtime.rkt" lit->coll new-instance*)
         (only-in (submod "../navigate.rkt" unchecked) resource-type-name?)
         (only-in (submod "../types.rkt" unchecked) known-type? item-of-type-tester item-is-tester)
         (only-in (submod "../value.rkt" unchecked) item->system)
         (only-in fhir/model/base primitive-type?)
         "literal.rkt" "input.rkt" (only-in "tree.rkt" supports-on?))

(provide closure-compile closure-supports?)
;; what ir/chez.rkt writes its code over: the same procedures, tests and analyses, so the code it
;; writes and the closures made here answer alike by construction wherever one stands for the other
(module+ for-generator
  (provide compile-r/fresh operation ev-r (struct-out done) item-body? truth-call? loop-kinds stage-of pushed?
           plain plain-integer none))
;; what tests/unboxed-test.rkt holds to the catalogue's implementations, form by form
(module+ for-test
  (provide compile-known-call compile-logic compile-exists compile-truth-of operation ev-r (struct-out done) unboxed?))

(define protocol fhir-node-protocol)

;; compiled-nodes : (ephemeron hasheq Expr -> Compiled), for the registry generation it was made in;
;; r-env-nodes, r-item-nodes : the same for the unboxed mode's two contexts (below)
(define compiled-nodes (make-ephemeron-hasheq))
(define r-env-nodes (make-ephemeron-hasheq))
(define r-item-nodes (make-ephemeron-hasheq))
(define item-bodies (make-ephemeron-hasheq))
(define compiled-generation -1)

;; unboxed? : the unboxed mode (below) is how a program is compiled, unless
;; FHIRPATH_EXPERIMENT_OFF=UNBOXED asks for every value as a list and an environment for every item
(define unboxed?
  (not (member "UNBOXED" (regexp-split #rx"," (or (getenv "FHIRPATH_EXPERIMENT_OFF") "")))))

;; closure-compile : Expr -> Compiled   memoised per node
(define (closure-compile x)
  (define now (type-registry-generation))
  (unless (eqv? compiled-generation now)
    (hash-clear! compiled-nodes) (hash-clear! r-env-nodes) (hash-clear! r-item-nodes) (hash-clear! item-bodies)
    (set! compiled-generation now))
  (or (hash-ref compiled-nodes x #f)
      (let ([c (cond [(not unboxed?) (compile-node x)]
                     [(truth-call? x) (compile-truth x #f)]          ; a Truth is no value: handed on as it is
                     [else (let ([r (compile-r x #f)]) (lambda (coll e) (r->coll (r coll e))))])])
        (hash-set! compiled-nodes x c)
        c)))

;; operation : Symbol -> Procedure   the implementation (else the reference's: a per-operation
;; fallback), or one that raises when it runs
(define (operation op)
  (or (operation-for 'ir-closure op)
      (lambda _ (fp-error 'semantic (format "no implementation of ~a" op)))))

;; ev : Compiled Coll Env -> Coll   the Evaluator a lazy operation is handed: a closure runs itself
(define (ev c coll e) (c coll e))

;; compile-node : Expr -> Compiled
(define (compile-node x)
  (match x
    [(ir-lit v _ _)
     (define lit (fhirpath-literal v))
     ;; a literal that is an error (@1940-02-30) raises when it runs, each time
     (define value (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll lit)))
     (if value (lambda (coll e) value) (lambda (coll e) (lit->coll lit)))]
    [(ir-var '$focus _ _) (lambda (coll e) coll)]
    [(ir-var '$this _ _) (lambda (coll e) (env-this e))]
    [(ir-var '$index _ _) (lambda (coll e) (list (env-index e)))]
    [(ir-var '$total _ _) (lambda (coll e) (env-total e))]
    [(ir-var name _ _) (lambda (coll e) (fp-error 'semantic (format "ir-closure keeps no variable ~a" name)))]
    [(ir-ext name _)
     (define text (symbol->string name))
     (lambda (coll e)
       (or (env-lookup-external e text) (fp-error 'semantic (format "unknown environment variable %~a" name))))]
    [(ir-let '() body _)
     (define cb (closure-compile body))
     (lambda (coll e) (cb coll (env-clone-vars e)))]
    [(ir-let _ _ _) (lambda (coll e) (fp-error 'semantic "ir-closure does not bind names: run this on ir-tree"))]
    [(ir-nav source s _)
     (define nav ((input-protocol-step protocol) s))
     (match source
       [(ir-var '$focus _ _) (lambda (coll e) (nav coll))]     ; a step of the focus: no source closure
       [_ (define cs (closure-compile source))
          (lambda (coll e) (nav (cs coll e)))])]
    [(ir-call op operands _) (compile-call (operation op) (map closure-compile operands))]
    [(ir-lazy-call op operands _)
     (define impl (operation op))
     (define cs (map closure-compile operands))
     (lambda (coll e) (impl cs coll e ev))]
    [(ir-if c t f _)                                          ; c is a Truth (the truth rule)
     (define cc (closure-compile c)) (define ct (closure-compile t)) (define cf (closure-compile f))
     (lambda (coll e) (if (cc coll e) (ct coll e) (cf coll e)))]
    [(ir-each (and kind (or 'any 'find)) (app push-source (? procedure? ps)) _ body _)
     (compile-stopping kind ps (closure-compile body))]
    [(ir-each kind source _ body _) (compile-each kind (closure-compile source) (closure-compile body))]
    [(ir-sort source keys _)
     (define cs (closure-compile source))
     (cond [(null? keys) (lambda (coll e) (sort (cs coll e) (lambda (x y) (< (sys-cmp x y) 0))))]
           [else
            (define ks (for/list ([k (in-list keys)]) (cons (closure-compile (car k)) (eq? (cdr k) 'desc))))
            (lambda (coll e) (sort (cs coll e) (lambda (x y) (< (keys-cmp/dirs ks x y e ev) 0))))])]
    [(ir-aggregate source _ body init _)
     (define cs (closure-compile source))
     (define cb (closure-compile body))
     (define ci (and init (closure-compile init)))
     (lambda (coll e)
       (define s (cs coll e))
       (define start (if ci (ci s e) '()))
       (for/fold ([total start]) ([x (in-list s)] [i (in-naturals)])
         (cb (list x) (env-with-total (proj-env e x i) total))))]
    [(ir-new type fields _)
     (define cfs (for/list ([f (in-list fields)]) (cons (car f) (closure-compile (cdr f)))))
     (lambda (coll e) (new-instance* type cfs coll e))]
    [_ (lambda (coll e) (fp-error 'semantic (format "ir-closure cannot run ~s" x)))]))

;; compile-call : Procedure (listof Compiled) -> Compiled   the operands in order, then the
;; implementation, the call's shape fixed by its number of operands
(define (compile-call impl cs)
  (match cs
    ['() (lambda (coll e) (impl e))]
    [(list c0) (lambda (coll e) (impl e (c0 coll e)))]
    [(list c0 c1) (lambda (coll e) (let* ([a (c0 coll e)] [b (c1 coll e)]) (impl e a b)))]
    [(list c0 c1 c2) (lambda (coll e) (let* ([a (c0 coll e)] [b (c1 coll e)] [c (c2 coll e)]) (impl e a b c)))]
    [_ (lambda (coll e) (apply impl e (for/list ([c (in-list cs)]) (c coll e))))]))

;; compile-each : Kind Compiled Compiled -> Compiled   ir-tree's loops; a test kind's body is a
;; Truth (a call of the truth op: the verifier holds every program to that)
(define (compile-each kind cs cb)
  (case kind
    [(map) (lambda (coll e)
             (define s (cs coll e))
             (append* (for/list ([x (in-list s)] [i (in-naturals)]) (cb (list x) (proj-env e x i)))))]
    [(filter) (lambda (coll e)
                (define s (cs coll e))
                (for/list ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) x))]
    [(all) (lambda (coll e)
             (define s (cs coll e))
             (list (for/and ([x (in-list s)] [i (in-naturals)]) (cb (list x) (proj-env e x i)))))]
    [(exists) (lambda (coll e)
                (define s (cs coll e))
                (list (pair? (for/list ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) x))))]
    [(any) (lambda (coll e)
             (define s (cs coll e))
             (list (for/or ([x (in-list s)] [i (in-naturals)]) (cb (list x) (proj-env e x i)))))]
    [(find) (lambda (coll e)
              (define s (cs coll e))
              (or (for/first ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) (list x)) '()))]
    [(repeat) (lambda (coll e) (repeat-proj (cs coll e) cb e ev))]
    [(repeat-all) (lambda (coll e) (repeat-all (cs coll e) cb e ev))]
    [else (lambda (coll e) (fp-error 'semantic (format "no loop of kind ~a" kind)))]))

;; ---- a stopping loop fed by its source, item by item ---------------------------------------------
;; any and find stop at the first item whose test holds (ir/fuse.rkt makes them only of a PURE test:
;; one that cannot raise or be seen). Fed by a pipeline — navigations and type filters over a base —
;; they take the source's items as the pipeline makes them, so no list of the source is built. The
;; pipeline still runs to its end after the loop has stopped (the DRAIN): every navigation the
;; source made before is made, so every node reads what it read (ir/fold.rkt, READS), and only the
;; tests the loop would not have run are not run. Exact only where the pipeline's stages cannot
;; raise (an error would come first in the source made whole): a step that names no resource type,
;; a type filter whose specifier is a known type; the base is made whole first, as before, so it may
;; raise. A Producer is (Coll Env (Item -> Any) -> Void): each item of the source, in order.

;; push-source : Expr -> Producer | #f   #f unless the source has at least one stage
(define (push-source x)
  (define p (stages x))
  (and p (not (eq? p 'base)) p))
;; stages : Expr -> Producer | 'base
(define (stages x)
  (define (base) 'base)
  (define (producer-of y)
    (match (stages y)
      ['base (define c (closure-compile y)) (lambda (coll e emit) (for-each emit (c coll e)))]
      [p p]))
  (match x
    [(ir-nav src (and step (or (step-field n _ _) (step-choice n _ _) (step-dyn n))) _)
     #:when (not (resource-type-name? n))
     (define nav ((input-protocol-step protocol) step))
     (define p (producer-of src))
     (lambda (coll e emit) (p coll e (lambda (it) (for-each emit (nav (list it))))))]
    [(ir-call (or 'fp.ofType 'fp.ofType/fast 'fp.op.as/fast 'fp.op.as) (list src (ir-lit (? symbol? t) _ _)) _)
     #:when (known-type? t)                              ; so the filter cannot raise
     (define p (producer-of src))
     (define of-type? (item-of-type-tester t))          ; this registry's: the closure is made again when it moves
     (lambda (coll e emit) (p coll e (lambda (it) (when (of-type? it) (emit it)))))]
    [_ (base)]))

;; compile-stopping : Kind Producer Compiled -> Compiled
(define (compile-stopping kind ps cb)
  (case kind
    [(any) (lambda (coll e)
             (define found? #f) (define i 0)
             (ps coll e (lambda (x) (unless found? (when (cb (list x) (proj-env e x i)) (set! found? #t)) (set! i (add1 i)))))
             (list found?))]
    [(find) (lambda (coll e)
              (define found #f) (define i 0)
              (ps coll e (lambda (x) (unless found (when (cb (list x) (proj-env e x i)) (set! found (list x))) (set! i (add1 i)))))
              (or found '()))]))

;; ---- the unboxed mode -----------------------------------------------------------------------------
;; The same programs, the same operations, with two things not made for every item (docs/
;; ir-optimization-plan.md, C, D and E; EXPERIMENTS.md, "Unboxed singletons"):
;;
;; A VALUE NEED NOT BE A LIST. An R is a Coll, or ONE item standing for the collection of it (no
;; item is a pair or '(): navigate.rkt). A field of one value is answered as the node holds it, a
;; path of such fields walks item to item, a test answers #t or #f; a list is made only where an
;; operation is handed one (`r->coll`). Which form a value has is seen when it is used (`pair?`,
;; `null?`), so nothing rests on an analysis.
;;
;; A LOOP'S ITEM NEED NOT HAVE AN ENVIRONMENT. An environment for an item holds $this, $index and a
;; scope of its own. A body that reads $this alone, binds no name and hands its environment to no
;; operation that looks at $this in it (`item-body?`) is compiled in the ITEM context: its focus is
;; the item, $this is its focus, and its Env is the loop's. Everything else is compiled in the ENV
;; context, as `compile-node` compiles it: $this, $index and $total are the environment's.
;;
;; An operation is the catalogue's implementation, handed lists, unless one of the forms below
;; answers for the shapes it knows and hands every other shape to the implementation: each is the
;; implementation's own answer (tests/unboxed-test.rkt holds each to it; the evaluator harness
;; holds the whole).
;; An RCompiled is (R Env -> R).

(define-syntax-rule (r->coll r) (let ([v r]) (if (or (pair? v) (null? v)) v (list v))))

;; ev-r : RCompiled|done Coll Env -> Coll   the Evaluator a lazy operation is handed in this mode
(struct done (coll))
(define (ev-r c coll e) (if (done? c) (done-coll c) (r->coll (c coll e))))

;; compile-r/fresh : Expr Boolean -> RCompiled   compile-r, for a caller that has not come through
;; closure-compile (which empties the tables when the registry has moved)
(define (compile-r/fresh x item?)
  (define now (type-registry-generation))
  (unless (eqv? compiled-generation now)
    (hash-clear! compiled-nodes) (hash-clear! r-env-nodes) (hash-clear! r-item-nodes) (hash-clear! item-bodies)
    (set! compiled-generation now))
  (compile-r x item?))

;; compile-r : Expr Boolean -> RCompiled   memoised per node and context
(define (compile-r x item?)
  (define table (if item? r-item-nodes r-env-nodes))
  (or (hash-ref table x #f)
      (let ([c (compile-r* x item?)])
        (hash-set! table x c)
        c)))

;; item-lazy-ops : the lazy operations that evaluate their operands against the focus and the Env
;; they were handed (a lazy FUNCTION evaluates its arguments against its subject, with $this set
;; in a new Env: only the ENV context can run one)
(define item-lazy-ops '(fp.op.and fp.op.or fp.once fp.cells))
(define loop-kinds '(map filter all exists any find repeat repeat-all))

;; item-body? : Expr -> Boolean   may the expression be compiled in the ITEM context?
(define (item-body? x)
  (define known (hash-ref item-bodies x 'unknown))
  (cond [(eq? known 'unknown) (define ok? (item-body?* x)) (hash-set! item-bodies x ok?) ok?]
        [else known]))
(define (item-body?* x)
  (match x
    [(ir-lit _ _ _) #t]
    [(ir-var (or '$focus '$this '$total) _ _) #t]
    [(ir-ext _ _) #t]
    [(ir-let '() body _) (item-body? body)]
    [(ir-nav source _ _) (item-body? source)]
    [(ir-call _ operands _) (andmap item-body? operands)]
    [(ir-lazy-call 'fp.exists (list s) _) (item-body? s)]
    [(ir-lazy-call op operands _) (and (memq op item-lazy-ops) (andmap item-body? operands))]
    [(ir-if c t f _) (and (item-body? c) (item-body? t) (item-body? f))]
    [(ir-each kind source _ _ _) (and (memq kind loop-kinds) (item-body? source))]   ; its body has its own context
    [_ #f]))

;; single : R -> Item | none   the one item of a value of one item
(define none (string->uninterned-symbol "none"))
(define-syntax-rule (single r)
  (let ([v r]) (cond [(pair? v) (if (null? (cdr v)) (car v) none)] [(null? v) none] [else v])))
;; plain-integer : Item -> Integer | #f   an Integer's System value; #f of any other item
(define (plain-integer x)
  (cond [(exact-integer? x) x]
        [(eq? x none) #f]
        [(primitive-type? x) (let ([v (item->system x)]) (and (exact-integer? v) v))]
        [else #f]))
;; plain : Item -> String | Boolean | none   a text's or a Boolean's System value; none of any other item
(define (plain x)
  (cond [(string? x) x]
        [(boolean? x) x]
        [(eq? x none) none]
        [(primitive-type? x) (let ([v (item->system x)]) (if (or (string? v) (boolean? v)) v none))]
        [else none]))

(define (compile-r* x item?)
  (define (sub y) (compile-r y item?))
  (match x
    [(ir-lit v _ _)
     (define lit (fhirpath-literal v))
     (define value (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll lit)))
     (if value (lambda (f e) value) (lambda (f e) (lit->coll lit)))]
    [(ir-var '$focus _ _) (lambda (f e) f)]
    [(ir-var '$this _ _) (if item? (lambda (f e) f) (lambda (f e) (env-this e)))]
    [(ir-var '$index _ _) (lambda (f e) (env-index e))]
    [(ir-var '$total _ _) (lambda (f e) (env-total e))]
    [(ir-var name _ _) (lambda (f e) (fp-error 'semantic (format "ir-closure keeps no variable ~a" name)))]
    [(ir-ext name _)
     (define text (symbol->string name))
     (lambda (f e)
       (or (env-lookup-external e text) (fp-error 'semantic (format "unknown environment variable %~a" name))))]
    [(ir-let '() body _)
     (define cb (sub body))
     (if item? cb (lambda (f e) (cb f (env-clone-vars e))))]      ; an item body binds nothing: no scope to open
    [(ir-nav source s _) (compile-nav-r source s item?)]
    [(ir-call op operands _) (or (compile-known-call op operands sub) (compile-call-r (operation op) (map sub operands)))]
    [(ir-lazy-call 'fp.exists (list s) _) (compile-exists (sub s))]
    [(ir-lazy-call (and op (or 'fp.op.and 'fp.op.or)) (list a b) _) (compile-logic op (operation op) (sub a) (sub b))]
    [(ir-lazy-call op operands _)
     (define impl (operation op))
     (define cs (map sub operands))
     (if item?
         (lambda (f e) (impl cs f e ev-r))
         (lambda (f e) (impl cs (r->coll f) e ev-r)))]
    [(ir-if c t f _)
     (define cc (compile-truth c item?)) (define ct (sub t)) (define cf (sub f))
     (lambda (f e) (if (cc f e) (ct f e) (cf f e)))]
    [(ir-each kind source _ body _) #:when (memq kind loop-kinds) (compile-loop kind source body item?)]
    [_                                                             ; sort, aggregate, a selector, a let that binds
     (define c (compile-node x))
     (if item?
         (lambda (f e) (fp-error 'semantic "ir-closure: a form of the ENV context in an item body"))
         (lambda (f e) (c (r->coll f) e)))]))

;; truth-call? : Expr -> Boolean   a call of the truth op: its answer is a Truth, never an R
(define (truth-call? x) (match x [(ir-call 'fp.is-true (list _) _) #t] [_ #f]))

;; compile-truth : Expr Boolean -> (R Env -> Boolean)   a test (the truth rule: a call of the truth op)
(define (compile-truth x item?)
  (match x
    [(ir-call 'fp.is-true (list c) _) (compile-truth-of (compile-r c item?))]
    [_ (define c (compile-r x item?)) (lambda (f e) (c f e))]))
;; compile-truth-of : RCompiled -> (R Env -> Boolean)   is the value [true]?
(define (compile-truth-of cc)
  (define impl (operation 'fp.is-true))
  (lambda (f e)
    (define r (cc f e))
    (cond [(eq? r #t) #t] [(eq? r #f) #f] [(null? r) #f]
          [else (impl e (r->coll r))])))

;; compile-nav-r : Expr Step Boolean -> RCompiled   a step, of one item with no list made
(define (compile-nav-r source s item?)
  (define st (item-step s))
  (define of-focus? (match source [(ir-var '$focus _ _) #t] [_ #f]))
  (define cs (and (not of-focus?) (compile-r source item?)))
  (cond
    [st
     (define (nav r)
       (cond [(pair? r) (if (null? (cdr r)) (st (car r)) (append-map (lambda (x) (r->coll (st x))) r))]
             [(null? r) '()]
             [else (st r)]))
     (if of-focus? (lambda (f e) (nav f)) (lambda (f e) (nav (cs f e))))]
    [else
     (define nav ((input-protocol-step protocol) s))
     (if of-focus? (lambda (f e) (nav (r->coll f))) (lambda (f e) (nav (r->coll (cs f e)))))]))

;; compile-call-r : Procedure (listof RCompiled) -> RCompiled   the operands in order, each as a
;; list, then the implementation
(define (compile-call-r impl cs)
  (match cs
    ['() (lambda (f e) (impl e))]
    [(list c0) (lambda (f e) (impl e (r->coll (c0 f e))))]
    [(list c0 c1) (lambda (f e) (let* ([a (r->coll (c0 f e))] [b (r->coll (c1 f e))]) (impl e a b)))]
    [(list c0 c1 c2) (lambda (f e) (let* ([a (r->coll (c0 f e))] [b (r->coll (c1 f e))] [c (r->coll (c2 f e))]) (impl e a b c)))]
    [_ (lambda (f e) (apply impl e (for/list ([c (in-list cs)]) (r->coll (c f e)))))]))

;; compile-known-call : Symbol (listof Expr) (Expr -> RCompiled) -> RCompiled | #f   an operation
;; answered here for the shapes named, by the implementation for every other: (call op …) is the
;; same either way. `sub` compiles an operand (in the call's context).
(define (compile-known-call op operands sub)
  (match* (op operands)
    ;; empty(), count(): the implementation's whole definition
    [('fp.empty (list s)) (define cs (sub s)) (lambda (f e) (null? (cs f e)))]
    [('fp.count (list s))
     (define cs (sub s))
     (lambda (f e) (let ([r (cs f e)]) (cond [(pair? r) (length r)] [(null? r) 0] [else 1])))]
    ;; not() of a Boolean, of nothing
    [('fp.not (list s))
     (define cs (sub s)) (define impl (operation op))
     (lambda (f e)
       (define r (cs f e))
       (cond [(eq? r #t) #f] [(eq? r #f) #t] [(null? r) '()] [else (impl e (r->coll r))]))]
    ;; = and != with a literal text (`status = 'final'`, the commonest test of a where): the other
    ;; value's one item a text; = is symmetric in its operands, and neither can raise
    [((or 'fp.op.= 'fp.op.!=) (or (list a (ir-lit (? string? text) _ _)) (list (ir-lit (? string? text) _ _) a)))
     (define ca (sub a)) (define impl (operation op)) (define lit (list text))
     (define lit-first? (not (eq? a (car operands))))         ; which operand the literal is
     (define equal-answer (eq? op 'fp.op.=))
     (lambda (f e)
       (define ra (ca f e))
       (define x (plain (single ra)))
       (cond [(string? x) (if (string=? x text) equal-answer (not equal-answer))]
             [(null? ra) '()]                              ; nothing = anything is nothing (a where over
                                                           ; items most of which lack the element)
             [lit-first? (impl e lit (r->coll ra))]
             [else (impl e (r->coll ra) lit)]))]
    ;; = and != of two values of one item each, both texts or both Booleans
    [((or 'fp.op.= 'fp.op.!=) (list a b))
     (define ca (sub a)) (define cb (sub b)) (define impl (operation op))
     (define equal-answer (eq? op 'fp.op.=))
     (lambda (f e)
       (define ra (ca f e)) (define rb (cb f e))
       (define x (plain (single ra))) (define y (plain (single rb)))
       (cond [(and (string? x) (string? y)) (if (string=? x y) equal-answer (not equal-answer))]
             [(and (boolean? x) (boolean? y)) (if (eq? x y) equal-answer (not equal-answer))]
             [(or (null? ra) (null? rb)) '()]
             [else (impl e (r->coll ra) (r->coll rb))]))]
    ;; < > <= >= of two Integers
    [((or 'fp.op.< 'fp.op.> 'fp.op.<= 'fp.op.>=) (list a b))
     (define ca (sub a)) (define cb (sub b)) (define impl (operation op))
     (define holds? (case op [(fp.op.<) <] [(fp.op.>) >] [(fp.op.<=) <=] [else >=]))
     (lambda (f e)
       (define ra (ca f e)) (define rb (cb f e))
       (define x (plain-integer (single ra))) (define y (plain-integer (single rb)))
       (if (and x y) (holds? x y) (impl e (r->coll ra) (r->coll rb))))]
    ;; implies of two Booleans
    [('fp.op.implies (list a b))
     (define ca (sub a)) (define cb (sub b)) (define impl (operation op))
     (lambda (f e)
       (define ra (ca f e)) (define rb (cb f e))
       (if (and (boolean? ra) (boolean? rb)) (or (not ra) rb) (impl e (r->coll ra) (r->coll rb))))]
    ;; the type operations of a known type (ir/variants.rkt puts the /fast forms where the type is a
    ;; complex one named by a literal): the items that are of it; is: whether the one item is
    [((or 'fp.ofType/fast 'fp.op.as/fast) (list s (ir-lit (? symbol? t) _ _)))
     #:when (known-type? t)
     (define cs (sub s)) (define of-type? (item-of-type-tester t))
     (lambda (f e)
       (define r (cs f e))
       (cond [(pair? r) (filter of-type? r)] [(null? r) '()] [(of-type? r) r] [else '()]))]
    [('fp.op.is/fast (list s (ir-lit (? symbol? t) _ _)))
     #:when (known-type? t)
     (define cs (sub s)) (define is? (item-is-tester t)) (define impl (operation op)) (define tc (list t))
     (lambda (f e)
       (define r (cs f e))
       (define x (single r))
       (cond [(null? r) '()] [(eq? x none) (impl e r tc)] [else (is? x)]))]
    [(_ _) #f]))

;; compile-exists : RCompiled -> RCompiled   exists() of no criterion: is anything there?
(define (compile-exists cs) (lambda (f e) (not (null? (cs f e)))))

;; compile-logic : Symbol Procedure RCompiled RCompiled -> RCompiled   and, or: of Booleans (and of
;; nothing on the right) decided here, the left first and the right only when it is read; any other
;; value handed to the implementation with what has been evaluated
(define (compile-logic op impl ca cb)
  (define deciding (eq? op 'fp.op.or))                     ; the left value that decides alone
  (lambda (f e)
    (define lv (ca f e))
    (cond [(eq? lv deciding) deciding]
          [(boolean? lv)
           (define rv (cb f e))
           (if (or (boolean? rv) (null? rv)) rv (impl (list (done (list lv)) (done (r->coll rv))) '() e ev-r))]
          [else (impl (list (done (r->coll lv)) cb) f e ev-r)])))

;; compile-loop : Kind Expr Expr Boolean -> RCompiled   a loop over its source's items. A body that
;; may stand in the ITEM context is handed the item and the loop's own Env; any other body is
;; compiled as `compile-each` runs it (a list of the item, an Env for it).
(define (compile-loop kind source body item?)
  (define ps (and (memq kind '(any find)) (r-push-source source item?)))
  (define cs (and (not ps) (compile-r source item?)))
  (define test? (memq kind '(filter all exists any find)))
  (cond
    [(memq kind '(repeat repeat-all))
     (define cb (closure-compile body))
     (if (eq? kind 'repeat)
         (lambda (f e) (repeat-proj (r->coll (cs f e)) cb e ev))
         (lambda (f e) (repeat-all (r->coll (cs f e)) cb e ev)))]
    [(item-body? body)
     (define cb (if test? (compile-truth body #t) (compile-r body #t)))
     (if ps (stopping-loop kind ps (lambda (x i e) (cb x e))) (item-loop kind cs cb))]
    [else
     (define cb (closure-compile body))
     (define (at x i e) (cb (list x) (proj-env e x i)))
     (if ps (stopping-loop kind ps at) (env-loop kind cs at))]))

;; item-loop : Kind RCompiled (Item Env -> R|Boolean) -> RCompiled   no Env and no list for an item
(define (item-loop kind cs cb)
  (case kind
    [(map) (lambda (f e)
             (define s (cs f e))
             (cond [(pair? s) (if (null? (cdr s))
                                  (cb (car s) e)
                                  (append* (for/list ([x (in-list s)]) (r->coll (cb x e)))))]
                   [(null? s) '()]
                   [else (cb s e)]))]
    [(filter) (lambda (f e)
                (define s (cs f e))
                (cond [(pair? s) (for/list ([x (in-list s)] #:when (cb x e)) x)]
                      [(null? s) '()]
                      [(cb s e) s]
                      [else '()]))]
    [(all) (lambda (f e)
             (define s (cs f e))
             (cond [(pair? s) (for/and ([x (in-list s)]) (cb x e))] [(null? s) #t] [else (cb s e)]))]
    [(exists) (lambda (f e)                                 ; every item tested
                (define s (cs f e))
                (cond [(pair? s) (for/fold ([found #f]) ([x (in-list s)]) (or (cb x e) found))]
                      [(null? s) #f]
                      [else (cb s e)]))]
    [(any) (lambda (f e)
             (define s (cs f e))
             (cond [(pair? s) (for/or ([x (in-list s)]) (cb x e))] [(null? s) #f] [else (cb s e)]))]
    [(find) (lambda (f e)
              (define s (cs f e))
              (cond [(pair? s) (or (for/first ([x (in-list s)] #:when (cb x e)) (list x)) '())]
                    [(null? s) '()]
                    [(cb s e) s]
                    [else '()]))]))

;; env-loop : Kind RCompiled (Item Index Env -> Coll|Boolean) -> RCompiled   compile-each's loops
;; over a source that may stand unboxed
(define (env-loop kind cs at)
  (case kind
    [(map) (lambda (f e)
             (define s (r->coll (cs f e)))
             (append* (for/list ([x (in-list s)] [i (in-naturals)]) (at x i e))))]
    [(filter) (lambda (f e)
                (define s (r->coll (cs f e)))
                (for/list ([x (in-list s)] [i (in-naturals)] #:when (at x i e)) x))]
    [(all) (lambda (f e)
             (define s (r->coll (cs f e)))
             (for/and ([x (in-list s)] [i (in-naturals)]) (at x i e)))]
    [(exists) (lambda (f e)
                (define s (r->coll (cs f e)))
                (pair? (for/list ([x (in-list s)] [i (in-naturals)] #:when (at x i e)) x)))]
    [(any) (lambda (f e)
             (define s (r->coll (cs f e)))
             (for/or ([x (in-list s)] [i (in-naturals)]) (at x i e)))]
    [(find) (lambda (f e)
              (define s (r->coll (cs f e)))
              (or (for/first ([x (in-list s)] [i (in-naturals)] #:when (at x i e)) (list x)) '()))]))

;; A Stage is what a pushed source's outermost form does with each item of the source below it:
;;   (list 'step Expr Step)        the step of the item (a step that has a form for one item)
;;   (list 'of-type Expr Symbol)   the item, when it is of the known type (so the test cannot raise)
;; stage-of : Expr -> Stage | #f
(define (stage-of x)
  (match x
    [(ir-nav src (and step (or (step-field n _ _) (step-choice n _ _) (step-dyn n))) _)
     #:when (and (not (resource-type-name? n)) (item-step step))
     (list 'step src step)]
    [(ir-call (or 'fp.ofType 'fp.ofType/fast 'fp.op.as/fast 'fp.op.as) (list src (ir-lit (? symbol? t) _ _)) _)
     #:when (known-type? t)
     (list 'of-type src t)]
    [_ #f]))
;; pushed? : Expr -> Boolean   is a stopping loop's source run stage by stage? Not when it has no
;; stage, and not when it is one step of a value that has none: the step's answer is the list the
;; node holds (there is no intermediate list to save), and a loop over it stops at its answer with
;; nothing left to read — where the pushed form went on handing every later item to a test that no
;; longer looked at it.
(define (pushed? source)
  (match (stage-of source)
    [#f #f]
    [(list 'step src _) (and (stage-of src) #t)]
    [_ #t]))

;; r-push-source : Expr Boolean -> RProducer | #f   the stages of a pushed source over values that
;; may stand unboxed: an RProducer is (R Env (Item -> Any) -> Void)
(define (r-push-source source item?)
  (and (pushed? source) (r-stages source item?)))
(define-syntax-rule (emit-all emit r)
  (let ([v r]) (cond [(pair? v) (for-each emit v)] [(null? v) (void)] [else (emit v)])))
;; r-stages : Expr Boolean -> RProducer   the items of x, stage by stage down to a value compiled whole
(define (r-stages x item?)
  (match (stage-of x)
    [(list 'step src step)
     (define st (item-step step))
     (define p (r-stages src item?))
     (lambda (f e emit) (p f e (lambda (it) (emit-all emit (st it)))))]
    [(list 'of-type src t)
     (define p (r-stages src item?))
     (define of-type? (item-of-type-tester t))
     (lambda (f e emit) (p f e (lambda (it) (when (of-type? it) (emit it)))))]
    [#f (define c (compile-r x item?)) (lambda (f e emit) (emit-all emit (c f e)))]))

;; stopping-loop : Kind RProducer (Item Index Env -> Boolean) -> RCompiled   compile-stopping's loops
(define (stopping-loop kind ps at)
  (case kind
    [(any) (lambda (f e)
             (define found? #f) (define i 0)
             (ps f e (lambda (x) (unless found? (when (at x i e) (set! found? #t)) (set! i (add1 i)))))
             found?)]
    [(find) (lambda (f e)
              (define found #f) (define i 0)
              (ps f e (lambda (x) (unless found (when (at x i e) (set! found (list x))) (set! i (add1 i)))))
              (or found '()))]))

;; closure-supports? : Program -> Boolean   what ir-tree supports (every operation implemented here,
;; or by the reference: operation-for), without a let that binds names
(define (closure-supports? p)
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
