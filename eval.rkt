#lang racket/base

;;; eval.rkt — the FHIRPath evaluator (everything is a collection).
;;;
;;; Navigation is schema-driven (navigate.rkt); operators live in operators.rkt; functions in
;;; functions.rkt (receiving the evaluator for lazy args + per-item $this binding). and/or
;;; short-circuit so an unreached erroring branch doesn't fire.
;;;
;;; Two evaluators, one semantics. `walk` is the tree walker and the reference: a `match` over the
;;; AST at every evaluation. `compile-fp` is a closure compiler: the same structural recursion with
;;; each clause returning a (Coll Env -> Coll) closure, made once per AST node, so what depends
;;; only on the expression is decided once — which node kind this is, the function a call names
;;; and its arity, a literal's value, a `|` operand's rewriting, and (navigate.rkt `navigator`) what
;;; a step answers for a node of the type it last met that does not hold its name. Two rules keep
;;; them identical: compiling never raises (what would raise does so when its closure RUNS, so an
;;; unreached branch raises nothing), and nothing is computed ahead that reads the input, the
;;; environment or the clock. tests/evaluator-test.rkt compares every result of the two.
;;; By default an expression is TIERED: the walker runs it until it has done `compile-after` nodes'
;;; worth of work, and from then on the Core IR does (ir.rkt: the expression lowered, optimized by
;;; the passes FHIRPATH_IR_PASSES names, then run by ir-closure). Preparing an expression costs 18 to
;;; 100 µs and saves 0.2 to 0.4 µs an evaluation of a short one, so one run once, or a dozen times,
;;; is cheapest walked; a loop over hundreds of items has spent the budget by the end of its first
;;; evaluation. The count is of work done, not of time: the same calls take the same tier in every
;;; run. ir.rkt and what it brings are loaded when an expression is first prepared.
;;; FHIRPATH_COMPILE_AFTER=n sets the budget (0: every expression prepared at once).
;;; FHIRPATH_EVALUATOR=ir-closure runs everything through the IR at once, =compiled the closure
;;; compiler above, =tree the walker, =ir-tree the IR's reference back end, =ir-chez the IR's code
;;; generator (ir/chez.rkt: machine code for every program); all are held equal by
;;; tests/evaluator-test.rkt. FHIRPATH_TIER=n keeps the default and has a program that
;;; holds a loop compiled to machine code at its n-th evaluation (ir.rkt; off unless set: a
;;; program costs about 5 ms to compile and a loop gains a few nanoseconds an item).

(require racket/contract racket/match racket/runtime-path (for-syntax racket/base)
         (submod "error.rkt" unchecked)
         "parser/ast.rkt"
         (submod "environment.rkt" unchecked)
         (only-in (submod "navigate.rkt" unchecked) navigate navigator)
         (only-in (submod "value.rkt" unchecked) item->system)
         (only-in (submod "operators.rkt" unchecked) apply-binop apply-unary)
         (only-in (submod "analyze.rkt" unchecked) analyze union-branch)
         (only-in fhir/model/node fhir? fhir-type)
         (only-in (submod fhir/model/registry unchecked) type-registry-generation)
         (only-in (submod "functions.rkt" unchecked) apply-function function-applier current-unresolved-references)
         (only-in "runtime.rkt" lit->coll eval-typeop item->system-1 new-instance*))

;; ir.rkt, loaded when an expression is first prepared (a process that walks every expression it
;; meets never loads the lowering, the passes, the verifier or a back end), in this module's own
;; namespace whatever namespace the caller is in; a runtime module path, so a standalone build
;; carries it
(define-runtime-module-path-index ir-module "ir.rkt")
(define (from-ir name)
  (parameterize ([current-namespace (variable-reference->empty-namespace (#%variable-reference))])
    (dynamic-require ir-module name)))
(define ir-direct* #f)
(define group-directs* #f)
;; ir-direct : Symbol ast Symbol|#f -> Direct
(define (ir-direct name ast type)
  (unless ir-direct* (set! ir-direct* (from-ir 'ir-direct)))
  (ir-direct* name ast type))
;; group-directs : Symbol (listof ast) Symbol|#f -> (values (listof Direct) (listof Symbol))
(define (group-directs name asts type)
  (unless group-directs* (set! group-directs* (from-ir 'group-directs)))
  (group-directs* name asts type))

(provide (contract-out
          [eval-fhirpath (->* (any/c list?) (#:externals hash? #:strict? boolean?) list?)]
          [fp-eval       (-> any/c list? env? list?)]
          ;; the two evaluators by name, for the test that holds them equal
          [fp-eval/tree     (-> any/c list? env? list?)]
          [fp-eval/compiled (-> any/c list? env? list?)]
          ;; through the Core IR, by a back end, with the focus's type when it is known
          [fp-eval/ir (-> (or/c 'ir-tree 'ir-closure 'ir-chez) any/c list? env? (or/c symbol? #f) list?)]
          ;; fhirpath-procedure by the evaluator named (the test's arms)
          [fhirpath-procedure/evaluator (->* (any/c (or/c 'strict 'lenient #f) (or/c 'tiered 'tree 'compiled 'ir-tree 'ir-closure 'ir-chez))
                                             (#:compile-after exact-nonnegative-integer?) procedure?)]
          ;; the work an expression is walked for before it is prepared, in walker nodes
          [compile-after exact-nonnegative-integer?]
          ;; fhirpath-procedure : ast [check] -> (roots [externals] -> Coll)   an expression made
          ;; ready to run many times: what `eval-fhirpath` does (check 'strict or 'lenient: the
          ;; static pass, then the evaluation) or `fp-eval` over a fresh environment (check #f),
          ;; with the arguments checked here, once, and not at every evaluation
          [fhirpath-procedure (->* (any/c) ((or/c 'strict 'lenient #f)) procedure?)]
          ;; fhirpath-procedures : asts [check] -> (roots [externals] [only] -> (vectorof Outcome))
          ;; several expressions over one input made ready together: their common parts computed
          ;; once a run (ir/group.rkt). Each Outcome is what fhirpath-procedure of the expression
          ;; answers (a Coll), or the exn:fail it raises; `only` (a vector of booleans) runs those
          ;; marked, the others answer #f
          [fhirpath-procedures (->* ((listof any/c)) ((or/c 'strict 'lenient #f)) procedure?)]
          [fhirpath-procedures/evaluator (-> (listof any/c) (or/c 'strict 'lenient #f) (or/c 'tiered 'tree 'compiled 'ir-tree 'ir-closure 'ir-chez) procedure?)]
          ;; resolve()'s misses, for a caller that must tell "false" from "cannot be decided"
          [current-unresolved-references (parameter/c (or/c #f box?))]))

;; experiment-off? : string -> boolean   FHIRPATH_EXPERIMENT_OFF names the experiments switched off
;; in this process (comma-separated), so two arms of one build can be timed one after the other
(define experiments-off
  (let ([v (getenv "FHIRPATH_EXPERIMENT_OFF")]) (if v (regexp-split #rx"," v) '())))
(define (experiment-off? name) (and (member name experiments-off) #t))
(define lean-entry-off? (experiment-off? "LEAN_ENTRY"))
;; evaluator : 'tiered | 'tree | 'compiled | 'ir-tree | 'ir-closure | 'ir-chez   the evaluator in
;; force in this process
(define evaluator
  (case (getenv "FHIRPATH_EVALUATOR")
    [("tree") 'tree] [("compiled") 'compiled] [("ir-tree") 'ir-tree] [("ir-closure") 'ir-closure]
    [("ir-chez") 'ir-chez] [else 'tiered]))
(define tree? (eq? evaluator 'tree))
(define tiered? (eq? evaluator 'tiered))

;; ---- the tier ---------------------------------------------------------------------------------
;; visits : the nodes the walker has visited in this process. What an evaluation adds to it is the
;; work that evaluation did, in a unit that is the same from run to run.
(define visits 0)
;; compile-after : Natural   the visits an expression is walked for before it is prepared
(define compile-after
  (let ([n (string->number (or (getenv "FHIRPATH_COMPILE_AFTER") ""))])
    (if (exact-nonnegative-integer? n) n 1000)))
;; A Spent is a box of the visits an expression (an AST, by identity: a text is parsed to one AST)
;; has cost so far, or of #t once it is prepared. It is the expression's, not a procedure's: a
;; consumer that makes a procedure anew for each use (a view compiled at every call) finds the
;; expression as warm as its earlier procedures left it.
;; spent-by : ast -> Spent   emptied when the type registry moves (the programs ir.rkt keeps are
;; emptied with it, so an expression earns its preparation again)
(define spent-by (make-ephemeron-hasheq))
(define spent-generation -1)
;; spent-of : ast Natural -> Spent   the expression's count under this registry generation
(define (spent-of ast now)
  (unless (eqv? spent-generation now) (hash-clear! spent-by) (set! spent-generation now))
  (or (hash-ref spent-by ast #f) (let ([b (box 0)]) (hash-set! spent-by ast b) b)))
;; walked/counted : Spent (-> Coll) -> Coll   one evaluation by the walker, its work added to the count
(define (walked/counted b thunk)
  (define before visits)
  (set-box! b (+ (unbox b) 1))                      ; an evaluation that raises has cost one
  (begin0 (thunk)
          (let ([s (unbox b)]) (unless (eq? s #t) (set-box! b (+ s (- visits before) -1))))))
;; prepared? : Spent Natural -> Boolean   has the expression spent this budget (and is it marked so)
(define (prepared? b budget)
  (define s (unbox b))
  (or (eq? s #t) (and (>= s budget) (begin (set-box! b #t) #t))))
;; tier-eval : ast Coll Env Symbol|#f -> Coll   the walker, until the expression has spent its budget
(define (tier-eval ast coll e type)
  (define b (spent-of ast (type-registry-generation)))
  (if (prepared? b compile-after)
      ((ir-direct 'ir-closure ast type) coll e)
      (walked/counted b (lambda () (walk ast coll e)))))
;; ir : 'ir-tree | 'ir-closure | 'ir-chez | #f   the IR back end in force, if one is
(define ir (and (memq evaluator '(ir-tree ir-closure ir-chez)) evaluator))

(define (eval-fhirpath ast root #:externals [ext (hash)] #:strict? [strict? #t])
  ;; static semantic pass, seeded with the input resource type (when the root is a single node)
  (define type (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
  (when type (analyze ast type #:strict? strict?))
  (define e (env root 0 '() (box (hash)) ext root))
  (cond [tiered? (tier-eval ast root e type)]
        [ir (fp-eval/ir ir ast root e type)]
        [else (fp-eval ast root e)]))

;; fp-eval : ast Coll Env -> Coll   by the evaluator in force
(define (fp-eval node coll e)
  (cond [tree? (walk node coll e)]
        [tiered? (tier-eval node coll e #f)]
        [ir (fp-eval/ir ir node coll e #f)]
        [else (fp-eval/compiled node coll e)]))
(define (fp-eval/tree node coll e) (walk node coll e))
(define (fp-eval/compiled node coll e) ((compile-fp node) coll e))
;; fp-eval/ir : Symbol ast Coll Env Symbol|#f -> Coll
(define (fp-eval/ir name node coll e type) ((ir-direct name node type) coll e))

;; fhirpath-procedures : (listof ast) [check] -> (roots [externals] [only] -> (vectorof Outcome))
;; Through the IR, per root type (a pair for the last type, a table for the others, for the registry
;; generation they were made in): each expression's static verdict (its error, kept, is the outcome
;; of every run), and the group's directs and cell keys. Another evaluator runs each expression's own
;; procedure.
(define (fhirpath-procedures asts [check 'strict]) (fhirpath-procedures/evaluator asts check evaluator))
(define (fhirpath-procedures/evaluator asts check evaluator)
  (define strict? (eq? check 'strict))
  (define n (length asts))
  (define no-externals (hash))
  (define (attempt thunk) (with-handlers ([exn:fail? values]) (thunk)))
  (case evaluator
    [(tiered ir-tree ir-closure ir-chez)
     ;; (a group is made to be run many times: under the tier it is prepared at once)
     (define backend (if (eq? evaluator 'tiered) 'ir-closure evaluator))
     ;; A Plan is (vector (vectorof Direct|exn) (listof Symbol))
     (define (plan-for type)
       (define refused (for/vector ([a (in-list asts)])
                         (and check type (attempt (lambda () (analyze a type #:strict? strict?) #f)))))
       (define-values (ds keys) (group-directs backend asts type))
       (vector (for/vector ([d (in-list ds)] [r (in-vector refused)]) (or r d)) keys))
     (define plans (cons -1 (make-hasheq)))
     (define last (cons #f #f))
     (define (plan root)
       (define type (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
       (define now (type-registry-generation))
       (cond [(and (eq? (car last) type) (eqv? (car plans) now) (cdr last))]
             [else
              (unless (eqv? (car plans) now) (set! plans (cons now (make-hasheq))))
              (define p (or (hash-ref (cdr plans) type #f) (let ([p (plan-for type)]) (hash-set! (cdr plans) type p) p)))
              (set! last (cons type p))
              p]))
     (lambda (root [ext no-externals] [only #f])
       (define p (plan root))
       (define cells (for/hasheq ([k (in-list (vector-ref p 1))]) (values k (box #f))))
       (for/vector #:length n ([d (in-vector (vector-ref p 0))] [i (in-naturals)])
         (cond [(and only (not (vector-ref only i))) #f]
               [(exn? d) d]
               [else (attempt (lambda () (d root (env root 0 '() (box cells) ext root))))])))]
    [else
     (define ps (for/vector ([a (in-list asts)]) (fhirpath-procedure/evaluator a check evaluator)))
     (lambda (root [ext no-externals] [only #f])
       (for/vector #:length n ([p (in-vector ps)] [i (in-naturals)])
         (if (and only (not (vector-ref only i))) #f (attempt (lambda () (p root ext))))))]))

;; fhirpath-procedure : ast [check] -> (roots [externals] -> Coll)
;; The procedure keeps the expression's compiled form and, for the static pass, the verdict for
;; the last root type it met (a pair replaced whole), so an expression run over resource after
;; resource of one type asks neither again.
(define (fhirpath-procedure ast [check 'strict]) (fhirpath-procedure/evaluator ast check evaluator))
(define (fhirpath-procedure/evaluator ast check evaluator #:compile-after [budget compile-after])
  (define strict? (eq? check 'strict))
  (define checked (cons #f #f))                      ; (type . #t) for the last type that passed
  (define (check! root)
    (when (and check (pair? root) (null? (cdr root)) (fhir? (car root)))
      (define type (fhir-type (car root)))
      (unless (and (eq? (car checked) type) (eqv? (cdr checked) (type-registry-generation)))
        (analyze ast type #:strict? strict?)
        (set! checked (cons type (type-registry-generation))))))
  (define no-externals (hash))
  ;; the compiled form, kept with the registry generation it was made under (compile-fp makes it
  ;; again when the registry has moved)
  (define compiled (cons -1 #f))
  (define (run)
    (define c compiled)
    (define now (type-registry-generation))
    (if (eqv? (car c) now)
        (cdr c)
        (let ([f (compile-fp ast)]) (set! compiled (cons now f)) f)))
  ;; through the IR: the back end's entry for the expression lowered for the root's type, kept per
  ;; type (an expression of a base type, `Resource.id`, meets one resource type after another) for
  ;; the registry generation they were made in (a pair replaced whole)
  (define ir-cache (cons -1 (make-hasheq)))
  (define ir-last (cons #f #f))                      ; (type . entry) of the last type met
  (define (ir-run name root)
    (define type (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
    (define now (type-registry-generation))
    (define last ir-last)
    (cond
      [(and (eq? (car last) type) (eqv? (car ir-cache) now) (cdr last))]
      [else
       (define c (if (eqv? (car ir-cache) now) ir-cache (let ([c (cons now (make-hasheq))]) (set! ir-cache c) c)))
       (define d (or (hash-ref (cdr c) type #f)
                     (let ([d (ir-direct name ast type)]) (hash-set! (cdr c) type d) d)))
       (set! ir-last (cons type d))
       d]))
  (case evaluator
    [(tree)
     (lambda (root [ext no-externals])
       (check! root)
       (walk ast root (env root 0 '() (box (hash)) ext root)))]
    [(tiered ir-tree ir-closure ir-chez)
     (define backend (if (eq? evaluator 'tiered) 'ir-closure evaluator))
     ;; under the tier: the expression's count for the registry generation `since` (asked again
     ;; when the registry has moved); any other evaluator has nothing to spend
     (define spent #f)
     (define since -1)
     ;; the lean entry: the root's type and the registry's generation asked once a call, and the
     ;; static verdict and the back end's entry kept together for the last type met (a vector
     ;; replaced whole); anything else takes the way above
     ;; (FHIRPATH_EXPERIMENT_OFF=LEAN_ENTRY: the check and the look-up at every call, as before)
     (define lean (vector #f -1 #f))
     (define (ready! root type now)
       (check! root)
       (define d (ir-run backend root))
       (set! lean (vector type now d))
       d)
     (if lean-entry-off?
         (lambda (root [ext no-externals])
           (check! root)
           ((ir-run backend root) root (env root 0 '() (box (hash)) ext root)))
     (lambda (root [ext no-externals])
       (define type (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
       (define now (type-registry-generation))
       (define l lean)
       (cond
         [(and (eq? (vector-ref l 0) type) (eqv? (vector-ref l 1) now) (vector-ref l 2))
          => (lambda (d) (d root (env root 0 '() (box (hash)) ext root)))]
         [else
          (unless (eqv? since now)
            (set! since now)
            (when (eq? evaluator 'tiered) (set! spent (spent-of ast now))))
          (cond [(and spent (not (prepared? spent budget)))
                 (check! root)
                 (walked/counted spent (lambda () (walk ast root (env root 0 '() (box (hash)) ext root))))]
                [else ((ready! root type now) root (env root 0 '() (box (hash)) ext root))])])))]
    [else
     (lambda (root [ext no-externals])
       (check! root)
       ((run) root (env root 0 '() (box (hash)) ext root)))]))

;; ---- the tree walker (the reference) ----------------------------------------------------------
(define (walk node coll e)
  (set! visits (add1 visits))
  (match node
    [(fp-lit v) (lit->coll v)]
    [(fp-var '$this) (env-this e)]
    [(fp-var '$index) (list (env-index e))]
    [(fp-var '$total) (env-total e)]
    [(fp-var k) (fp-error 'semantic (format "unknown variable ~a" k))]
    [(fp-extern name)
     (or (env-lookup-external e name) (fp-error 'semantic (format "unknown environment variable %~a" name)))]
    [(fp-invoke #f name) (navigate coll name)]
    [(fp-invoke target name) (navigate (walk target coll e) name)]
    [(fp-index target idx)
     (define t (walk target coll e))
     (define iv (item->system-1 (walk idx coll e)))
     (if (and (exact-integer? iv) (>= iv 0) (< iv (length t))) (list (list-ref t iv)) '())]
    [(fp-unop op operand) (apply-unary op (walk operand coll e))]
    [(fp-typeop op operand type) (eval-typeop op (walk operand coll e) type)]
    [(fp-binop op l r) (eval-binop op l r coll e)]
    [(fp-call target name args)
     (define subject (if target (walk target coll e) coll))
     (apply-function name subject args e walk coll)]
    ;; an instance selector (3.0.0): "If the input collection contains multiple items, the
    ;; evaluation … will end and signal an error … If the input collection is empty, the result is
    ;; empty." Each element's value is evaluated against the input, in its own scope
    [(fp-new type elements)
     (new-instance* type (for/list ([el (in-list elements)]) (cons (car el) (lambda (coll e) (walk (cdr el) coll e)))) coll e)]
    ;; `desc` is said of a sort() key, and only there (sort reads it)
    [(fp-desc _) (fp-error 'semantic "desc qualifies a key of sort(), and only there")]
    [_ (fp-error 'semantic (format "cannot evaluate ~s" node))]))

;; ---- the closure compiler ---------------------------------------------------------------------
;; A Compiled is (Coll Env -> Coll).
;; compiled-nodes : node -> Compiled. Ephemeron-keyed: a closure refers to its node, so a weak table
;; would keep every entry alive; with ephemerons an entry goes when its AST does. What a closure
;; decided ahead may rest on the type registry (a `|` operand's head naming a resource type, a
;; step's plan for a type), so the table is emptied when the registry's generation moves.
(define compiled-nodes (make-ephemeron-hasheq))
(define compiled-generation -1)

;; compile-fp : ast -> Compiled   memoised per node
(define (compile-fp node)
  (define now (type-registry-generation))
  (unless (eqv? compiled-generation now)
    (hash-clear! compiled-nodes)
    (set! compiled-generation now))
  (or (hash-ref compiled-nodes node #f)
      (let ([c (compile-node node)])
        (hash-set! compiled-nodes node c)
        c)))

;; compiled-ev : the Evaluator a compiled call hands its function (ast Coll Env -> Coll)
(define (compiled-ev ast coll e) ((compile-fp ast) coll e))

;; compile-node : ast -> Compiled   walk, clause by clause, deciding ahead what the node fixes
(define (compile-node node)
  (match node
    [(fp-lit v)
     ;; a literal that is an error (@1940-02-30) raises when it runs, each time
     (define value (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll v)))
     (if value (lambda (coll e) value) (lambda (coll e) (lit->coll v)))]
    [(fp-var '$this) (lambda (coll e) (env-this e))]
    [(fp-var '$index) (lambda (coll e) (list (env-index e)))]
    [(fp-var '$total) (lambda (coll e) (env-total e))]
    [(fp-var k) (lambda (coll e) (fp-error 'semantic (format "unknown variable ~a" k)))]
    [(fp-extern name)
     (lambda (coll e)
       (or (env-lookup-external e name) (fp-error 'semantic (format "unknown environment variable %~a" name))))]
    [(fp-invoke #f name) (step name)]
    [(fp-invoke target name)
     (define ct (compile-fp target))
     (define nav (step name))
     (lambda (coll e) (nav (ct coll e)))]
    [(fp-index target idx)
     (define ct (compile-fp target)) (define ci (compile-fp idx))
     (lambda (coll e)
       (define t (ct coll e))
       (define iv (item->system-1 (ci coll e)))
       (if (and (exact-integer? iv) (>= iv 0) (< iv (length t))) (list (list-ref t iv)) '()))]
    [(fp-unop op operand)
     (define c (compile-fp operand))
     (lambda (coll e) (apply-unary op (c coll e)))]
    [(fp-typeop op operand type)
     (define c (compile-fp operand))
     (lambda (coll e) (eval-typeop op (c coll e) type))]
    [(fp-binop op l r) (compile-binop op l r)]
    [(fp-call target name args)
     (define call (function-applier name args (call-ev args)))
     (cond [target (define ct (compile-fp target))
                   (lambda (coll e) (call (ct coll e) e coll))]
           [else (lambda (coll e) (call coll e coll))])]
    [(fp-new type elements)
     (define compiled (for/list ([el (in-list elements)]) (cons (car el) (compile-fp (cdr el)))))
     (lambda (coll e) (new-instance* type compiled coll e))]
    [(fp-desc _) (lambda (coll e) (fp-error 'semantic "desc qualifies a key of sort(), and only there"))]
    [_ (lambda (coll e) (fp-error 'semantic (format "cannot evaluate ~s" node)))]))

;; step : Symbol -> (Coll [Env] -> Coll)   one member step, with its inline cache (navigate.rkt)
(define (step name)
  (if (experiment-off? "STEP_CACHE")
      (lambda (coll [e #f]) (navigate coll name))
      (let ([nav (navigator name)]) (case-lambda [(coll) (nav coll)] [(coll e) (nav coll)]))))

;; call-ev : (listof ast) -> Evaluator   the evaluator a call's function is handed: its own
;; arguments run by the closures compiled here (found by identity among a handful), any other AST
;; the function evaluates (a sort key's operand) by its compiled closure, found in the table
(define (call-ev args)
  (match (for/list ([a (in-list args)]) (cons a (compile-fp a)))
    ['() compiled-ev]
    [(list (cons a c)) (lambda (ast coll e) (if (eq? ast a) (c coll e) ((compile-fp ast) coll e)))]
    [table (lambda (ast coll e)
             (define known (assq ast table))
             (if known ((cdr known) coll e) ((compile-fp ast) coll e)))]))

;; compile-binop : Symbol ast ast -> Compiled   eval-binop, compiled
(define (compile-binop op l r)
  (case op
    [(and)
     (define cl (compile-fp l)) (define cr (compile-fp r))
     (lambda (coll e)
       (define lv (cl coll e))
       (if (equal? lv (list #f)) (list #f) (apply-binop 'and lv (cr coll e))))]
    [(or)
     (define cl (compile-fp l)) (define cr (compile-fp r))
     (lambda (coll e)
       (define lv (cl coll e))
       (if (equal? lv (list #t)) (list #t) (apply-binop 'or lv (cr coll e))))]
    [(union)
     (define cl (compile-fp (union-branch l))) (define cr (compile-fp (union-branch r)))
     (lambda (coll e)
       (apply-binop 'union (cl coll (env-clone-vars e)) (cr coll (env-clone-vars e))))]
    [else
     (define cl (compile-fp l)) (define cr (compile-fp r))
     (lambda (coll e) (let* ([a (cl coll e)] [b (cr coll e)]) (apply-binop op a b)))]))

;; eval-binop : the walker's binary operators. and/or short-circuit; everything else is eager
(define (eval-binop op l r coll e)
  (case op
    [(and)
     (define lv (walk l coll e))
     (if (equal? lv (list #f)) (list #f) (apply-binop (quote and) lv (walk r coll e)))]
    [(or)
     (define lv (walk l coll e))
     (if (equal? lv (list #t)) (list #t) (apply-binop (quote or) lv (walk r coll e)))]
    ;; each operand gets its own variable scope (defineVariable must not leak across |); an operand
    ;; whose head names a resource type selects the input of that type (analyze.rkt `union-branch`:
    ;; over a Patient, `Patient.name.given | Practitioner.name.given` is the Patient's given names)
    [(union)
     (apply-binop 'union (walk (union-branch l) coll (env-clone-vars e))
                  (walk (union-branch r) coll (env-clone-vars e)))]
    [else (apply-binop op (walk l coll e) (walk r coll e))]))

(module+ test
  (require rackunit (only-in fhir/r5/schemas)
           (only-in fhir/serialize/from-json from-json)
           (only-in fhir/result/result ok-value)
           (only-in "parser/parse.rkt" parse-fhirpath))
  (define (node js) (ok-value (from-json js #:lenient? #t)))
  (define patient
    (node (hasheq 'resourceType "Patient" 'id "p1" 'gender "male"
                  'name (list (hasheq 'family "Chalmers" 'given (list "Peter" "James"))))))
  (define practitioner
    (node (hasheq 'resourceType "Practitioner" 'id "d1" 'name (list (hasheq 'given (list "Adam"))))))
  ;; hasValue() is about a single item: of several it is false (it answered for the first)
  (check-equal? (map item->system (eval-fhirpath (parse-fhirpath "Patient.name.given.hasValue()") (list patient))) '(#f))
  (check-equal? (map item->system (eval-fhirpath (parse-fhirpath "Patient.name.given.first().hasValue()") (list patient))) '(#t))
  (check-equal? (map item->system (eval-fhirpath (parse-fhirpath "Patient.gender.hasValue()") (list patient))) '(#t))
  ;; run : string node -> (listof system value) | the error's message
  (define (run s root)
    (with-handlers ([exn:fp? exn-message])
      (map item->system (eval-fhirpath (parse-fhirpath s) (list root)))))
  ;; a search parameter that serves several types is a union of paths, each rooted at its type: over
  ;; one resource the branches of the other types contribute nothing (it was `no element
  ;; Patient.Practitioner`)
  (check-equal? (run "Patient.name.given | Practitioner.name.given" patient) '("Peter" "James"))
  (check-equal? (run "Patient.name.given | Practitioner.name.given" practitioner) '("Adam"))
  (check-equal? (run "Practitioner.name.given | Patient.name.family | RelatedPerson.name.family" patient) '("Chalmers"))
  (check-equal? (run "(Practitioner.name.where(given.exists())[0] as HumanName).given | Patient.gender" patient) '("male"))
  ;; the rest of an empty branch still runs: exists() of nothing is false, not nothing
  (check-equal? (run "Practitioner.name.exists() | Patient.name.exists()" patient) '(#f #t))
  (check-equal? (run "(Patient.name | Practitioner.name).given.count()" patient) '(2))
  ;; an ancestor's name is the input itself, in a union as elsewhere
  (check-equal? (run "Resource.id | Patient.gender" patient) '("p1" "male"))
  ;; what stays an error: another type's name outside a union (HL7's testSimpleWithWrongContext), a
  ;; misspelt element in the other type's branch, a name that is neither a type nor an element
  (check-equal? (run "Practitioner.name.given" patient) "fhirpath: no element Patient.Practitioner")
  (check-equal? (run "Encounter.name.given" patient) "fhirpath: no element Patient.Encounter")
  (check-equal? (run "Patient.name.given | Practitioner.nmae" patient)
                "fhirpath: no element Practitioner.nmae (did you mean `name`?)")
  (check-equal? (run "Patient.name.given | Practicioner.name.given" patient)
                "fhirpath: no element Patient.Practicioner")
  (check-equal? (run "activ" patient) "fhirpath: no element Patient.activ (did you mean `active`?)")
  ;; without the static pass (several inputs: no one type to seed it with) navigation agrees
  (check-equal? (map item->system (eval-fhirpath (parse-fhirpath "Patient.name.given | Practitioner.name.given")
                                                 (list patient practitioner)))
                '("Peter" "James" "Adam"))
  (check-exn #rx"Practitioner is not the context"
             (lambda () (eval-fhirpath (parse-fhirpath "Practitioner.name.given") (list patient patient)))))
