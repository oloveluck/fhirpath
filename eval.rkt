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
;;; `fp-eval` and `eval-fhirpath` run through the Core IR by default (ir.rkt: the expression lowered,
;;; optimized by the passes FHIRPATH_IR_PASSES names, then run by ir-closure). FHIRPATH_EVALUATOR=
;;; compiled runs the closure compiler above, =tree the walker, =ir-tree the IR's reference back end;
;;; the four are held equal by tests/evaluator-test.rkt.

(require racket/contract racket/match
         (submod "error.rkt" unchecked)
         "parser/ast.rkt"
         (submod "environment.rkt" unchecked)
         (only-in (submod "navigate.rkt" unchecked) navigate navigator)
         (only-in (submod "value.rkt" unchecked) item->system)
         (only-in (submod "operators.rkt" unchecked) apply-binop apply-unary)
         (only-in (submod "analyze.rkt" unchecked) analyze union-branch)
         (only-in fhir/model/node fhir? fhir-type)
         (only-in fhir/model/registry type-registry-generation)
         (only-in (submod "functions.rkt" unchecked) apply-function function-applier current-unresolved-references)
         (only-in "runtime.rkt" lit->coll eval-typeop item->system-1 new-instance*)
         (only-in "ir.rkt" ir-direct))

(provide (contract-out
          [eval-fhirpath (->* (any/c list?) (#:externals hash? #:strict? boolean?) list?)]
          [fp-eval       (-> any/c list? env? list?)]
          ;; the two evaluators by name, for the test that holds them equal
          [fp-eval/tree     (-> any/c list? env? list?)]
          [fp-eval/compiled (-> any/c list? env? list?)]
          ;; through the Core IR, by a back end, with the focus's type when it is known
          [fp-eval/ir (-> (or/c 'ir-tree 'ir-closure) any/c list? env? (or/c symbol? #f) list?)]
          ;; fhirpath-procedure by the evaluator named (the test's arms)
          [fhirpath-procedure/evaluator (-> any/c (or/c 'strict 'lenient #f) (or/c 'tree 'compiled 'ir-tree 'ir-closure) procedure?)]
          ;; fhirpath-procedure : ast [check] -> (roots [externals] -> Coll)   an expression made
          ;; ready to run many times: what `eval-fhirpath` does (check 'strict or 'lenient: the
          ;; static pass, then the evaluation) or `fp-eval` over a fresh environment (check #f),
          ;; with the arguments checked here, once, and not at every evaluation
          [fhirpath-procedure (->* (any/c) ((or/c 'strict 'lenient #f)) procedure?)]
          ;; resolve()'s misses, for a caller that must tell "false" from "cannot be decided"
          [current-unresolved-references (parameter/c (or/c #f box?))]))

;; experiment-off? : string -> boolean   FHIRPATH_EXPERIMENT_OFF names the experiments switched off
;; in this process (comma-separated), so two arms of one build can be timed one after the other
(define experiments-off
  (let ([v (getenv "FHIRPATH_EXPERIMENT_OFF")]) (if v (regexp-split #rx"," v) '())))
(define (experiment-off? name) (and (member name experiments-off) #t))
;; evaluator : 'tree | 'compiled | 'ir-tree | 'ir-closure   the evaluator in force in this process
(define evaluator
  (case (getenv "FHIRPATH_EVALUATOR")
    [("tree") 'tree] [("compiled") 'compiled] [("ir-tree") 'ir-tree] [else 'ir-closure]))
(define tree? (eq? evaluator 'tree))
;; ir : 'ir-tree | 'ir-closure | #f   the IR back end in force, if one is
(define ir (and (memq evaluator '(ir-tree ir-closure)) evaluator))

(define (eval-fhirpath ast root #:externals [ext (hash)] #:strict? [strict? #t])
  ;; static semantic pass, seeded with the input resource type (when the root is a single node)
  (define type (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
  (when type (analyze ast type #:strict? strict?))
  (define e (env root 0 '() (box (hash)) ext root))
  (if ir (fp-eval/ir ir ast root e type) (fp-eval ast root e)))

;; fp-eval : ast Coll Env -> Coll   by the evaluator in force
(define (fp-eval node coll e)
  (cond [tree? (walk node coll e)]
        [ir (fp-eval/ir ir node coll e #f)]
        [else (fp-eval/compiled node coll e)]))
(define (fp-eval/tree node coll e) (walk node coll e))
(define (fp-eval/compiled node coll e) ((compile-fp node) coll e))
;; fp-eval/ir : Symbol ast Coll Env Symbol|#f -> Coll
(define (fp-eval/ir name node coll e type) ((ir-direct name node type) coll e))

;; fhirpath-procedure : ast [check] -> (roots [externals] -> Coll)
;; The procedure keeps the expression's compiled form and, for the static pass, the verdict for
;; the last root type it met (a pair replaced whole), so an expression run over resource after
;; resource of one type asks neither again.
(define (fhirpath-procedure ast [check 'strict]) (fhirpath-procedure/evaluator ast check evaluator))
(define (fhirpath-procedure/evaluator ast check evaluator)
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
    [(ir-tree ir-closure)
     (lambda (root [ext no-externals])
       (check! root)
       ((ir-run evaluator root) root (env root 0 '() (box (hash)) ext root)))]
    [else
     (lambda (root [ext no-externals])
       (check! root)
       ((run) root (env root 0 '() (box (hash)) ext root)))]))

;; ---- the tree walker (the reference) ----------------------------------------------------------
(define (walk node coll e)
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
