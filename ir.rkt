#lang racket/base

;;; ir.rkt — FHIRPath through the Core IR (fhir/ir; docs/core-ir.md phases 0 and 1).
;;;
;;; An expression is lowered (ir/lower.rkt: the AST to the level `core`, then lexical addresses)
;;; and run by a back end registered with fhir/ir/backend:
;;;   ir-tree      the reference: a match per form at every evaluation (ir/tree.rkt)
;;;   ir-closure   the same recursion compiled to closures once (ir/closure.rkt)
;;;   ir-chez      the closures' unboxed forms written as Racket code, compiled once to machine code
;;;                (ir/chez.rkt): every program at once under FHIRPATH_EVALUATOR=ir-chez, or — the
;;;                TIER, FHIRPATH_TIER=n — a program of ir-closure's that holds a loop, at its n-th
;;;                evaluation
;;; Both run the catalogue's implementations (ir/catalogue.rkt: an entry per function of
;;; functions.rkt and per operator) and read data through the Input protocol (ir/input.rkt).
;;; FHIRPATH_EVALUATOR=ir-tree|ir-closure routes eval.rkt's entries (fp-eval, eval-fhirpath,
;;; fhirpath-procedure) through here; the default is still eval.rkt's own closure compiler.
;;;
;;; A lowered program is kept per AST (by identity), focus type and the optimization passes in force
;;; (ir/optimize.rkt: FHIRPATH_IR_PASSES, `current-ir-passes`), and a back end's direct entry per
;;; program, both for as long as the type registry is what it was: a step's resolution and a `|`
;;; operand's rewriting rest on it. The passes run after the lowering, each output verified.
;;; A program lowered for a type is asked for only for an input that is ONE resource of that type
;;; (eval.rkt's entries; the passes rely on it: the root focus holds one item).

(require racket/contract racket/match
         fhir/ir/ast fhir/ir/backend
         (only-in fhir/ir/check verify problem-where problem-message)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in (submod fhir/model/registry unchecked) type-registry-generation)
         "ir/catalogue.rkt" "ir/lower.rkt" (only-in "ir/optimize.rkt" optimize current-ir-passes)
         (only-in "ir/tree.rkt" tree-eval tree-supports?)
         (only-in "ir/closure.rkt" closure-compile closure-supports?)
         (only-in "ir/chez.rkt" chez-compile chez-supports? loop-program?)
         (only-in "ir/group.rkt" share-programs))

(provide (contract-out
          [lowered       (->* (any/c (or/c symbol? #f)) ((listof symbol?)) expr-program?)]
          [ir-direct     (-> (or/c 'ir-tree 'ir-closure 'ir-chez) any/c (or/c symbol? #f) procedure?)]
          [program-direct (-> (or/c 'ir-tree 'ir-closure 'ir-chez) expr-program? procedure?)]
          ;; group-directs : name asts type -> (values directs keys)   the expressions lowered for
          ;; one type, their common parts shared (ir/group.rkt), each verified and made ready; a run
          ;; gives every one a scope holding a fresh cell for each key
          [group-directs (-> (or/c 'ir-tree 'ir-closure 'ir-chez) (listof any/c) (or/c symbol? #f) (values (listof procedure?) (listof symbol?)))]
          [ir-evaluator? (-> any/c boolean?)]
          ;; the tier: the evaluations after which a loop program of ir-closure's is compiled to
          ;; machine code (#f: never, the default), and a program's entry under one
          [current-tier-after (parameter/c (or/c exact-positive-integer? #f))]
          [tiered-direct (-> expr-program? exact-positive-integer? procedure?)]))

;; ir-evaluator? : Any -> Boolean   a name FHIRPATH_EVALUATOR may give an IR back end
(define (ir-evaluator? x) (and (memq x '(ir-tree ir-closure ir-chez)) #t))

;; ---- the caches -------------------------------------------------------------------------------
(define generation -1)
(define lowerings (make-ephemeron-hasheq))   ; ast -> (hash (cons type pass-names) -> Program)
(define directs (make-ephemeron-hasheq))     ; Program -> (hasheq backend -> Direct)
(define (fresh!)
  (define now (type-registry-generation))
  (unless (eqv? generation now)
    (hash-clear! lowerings) (hash-clear! directs)
    (set! generation now)))

;; lowered : ast Symbol|#f [(listof Symbol)] -> Program   the expression lowered for a focus of this
;; type, through the passes named, once, and verified: a program that does not verify (fhir/ir/check
;; with FHIRPath's dialect, every var addressed, every step held to the type it names:
;; fhir/ir/schema-check) is refused before it runs — that is a fault of the lowering or of a pass,
;; never of the expression (`exn:fail`, naming the problems)
(define (lowered ast type [passes (current-ir-passes)])
  (fresh!)
  (define known (hash-ref lowerings ast #hash()))
  (define key (cons type passes))
  (or (hash-ref known key #f)
      (let* ([p0 (lower-program ast type)]
             [_ (check! ast type 'lowering p0)]
             [p (optimize p0 type passes #:verify (lambda (q) (problems-of q)) #:verified? #t)])
        (hash-set! lowerings ast (hash-set known key p))
        p)))

;; problems-of : Program -> (listof Problem)   everything the verifier asks of a FHIRPath program
(define (problems-of p) (verify p #:addressed? #t #:dialect fhirpath-dialect #:step-check fhir-step-problem))
;; check! : ast Symbol|#f Symbol Program -> Void   refuses a program that does not verify
(define (check! ast type who p)
  (define problems (problems-of p))
  (unless (null? problems)
    (error 'fhirpath "the Core IR ~a of ~s (focus ~a) made a program that does not verify: ~a"
           who ast type (for/list ([pr (in-list problems)]) (format "~s: ~a" (problem-where pr) (problem-message pr))))))

;; A Direct is (Coll Env -> Coll): a back end's own in-process entry.
;; program-direct : Symbol Program -> Direct   once per program and back end
(define (program-direct name p)
  (fresh!)
  (define known (hash-ref directs p #hasheq()))
  (or (hash-ref known name #f)
      (let ([d (compiled-direct (let-values ([(c _by) (compile-program p name)]) c))])
        (hash-set! directs p (hash-set known name d))
        d)))

;; group-directs : Symbol (listof ast) Symbol|#f -> (values (listof Direct) (listof Symbol))
(define (group-directs name asts type)
  (define-values (ps keys) (share-programs (for/list ([a (in-list asts)]) (lowered a type)) type))
  (for ([a (in-list asts)] [p (in-list ps)]) (check! a type 'group p))
  (values (for/list ([p (in-list ps)]) (program-direct name p)) keys))

;; ir-direct : Symbol ast Symbol|#f -> Direct
(define (ir-direct name ast type) (program-direct name (lowered ast type)))

;; ---- the back ends ----------------------------------------------------------------------------
;; with-sink : Direct -> Run   a run that pushes the direct entry's items; Input is (cons Coll Env)
(define (with-sink direct)
  (lambda (input sink) (for ([x (in-list (direct (car input) (cdr input)))]) (sink x))))

(define (tree-compile p)
  (define x (expr-program-expr p))
  (define direct (lambda (coll e) (tree-eval x coll e)))
  (make-compiled (with-sink direct) #:direct direct))

;; ---- the tier ----------------------------------------------------------------------------------
;; Machine code for a loop (ir/chez.rkt) saves a few nanoseconds an item and costs about 5 ms to
;; compile (measured: EXPERIMENTS.md, "Native code for loops"), so it pays only for a program that
;; walks long lists thousands of times. OFF unless FHIRPATH_TIER=n says after how many evaluations
;; a program that holds a loop is compiled: a process that evaluates the same expressions over
;; large Bundles for a long time is who sets it.
(define current-tier-after
  (make-parameter (let ([n (string->number (or (getenv "FHIRPATH_TIER") ""))])
                    (and n (exact-positive-integer? n) n))))

;; tiered : Expr Direct Natural -> Direct   the closures for the first `after` - 1 evaluations, then
;; the program's machine code (compiled at that evaluation, before it runs); the closures for good
;; if compiling fails (a build with no compiler)
(define (tiered x closures after)
  (define left after)                             ; evaluations until it is compiled; #f once it has been
  (define run closures)
  (lambda (coll e)
    (when left
      (set! left (sub1 left))
      (when (<= left 0)
        (set! left #f)
        (set! run (with-handlers ([exn:fail? (lambda (_) closures)]) (chez-compile x)))))
    (run coll e)))

;; tiered-direct : Program Natural -> Direct   a program's entry under the tier (not kept: for tests)
(define (tiered-direct p after)
  (define x (expr-program-expr p))
  (tiered x (closure-compile x) after))

(define (closure-compile-program p)
  (define x (expr-program-expr p))
  (define closures (closure-compile x))
  (define after (current-tier-after))
  (define direct (if (and after (loop-program? x)) (tiered x closures after) closures))
  (make-compiled (with-sink direct) #:direct direct))

(register-backend! (backend 'ir-tree tree-supports? tree-compile) #:reference? #t)
(register-backend! (backend 'ir-closure closure-supports? closure-compile-program))

;; ir-chez: the program's code written and compiled to machine code (ir/chez.rkt); opt-in
;; (FHIRPATH_EVALUATOR=ir-chez), a program it does not support compiled by the reference
(define (chez-compile-program p)
  (define direct (chez-compile (expr-program-expr p)))
  (make-compiled (with-sink direct) #:direct direct))
(register-backend! (backend 'ir-chez chez-supports? chez-compile-program))

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fhir/model/node fhir)
           (only-in "parser/parse.rkt" parse-fhirpath)
           (only-in "environment.rkt" make-env))
  (define pat (fhir 'Patient (hasheq 'gender "male" 'name (list (fhir 'HumanName (hasheq 'given (list "Ann" "Bo")))))))
  (define (run name text [type 'Patient])
    (with-handlers ([exn:fail? exn-message])
      ((ir-direct name (parse-fhirpath text) type) (list pat) (make-env (list pat)))))
  (for ([b '(ir-tree ir-closure ir-chez)])
    (check-equal? (run b "name.given") '("Ann" "Bo"))
    (check-equal? (run b "name.given.where($this = 'Bo')") '("Bo"))
    (check-equal? (run b "name.given.count() + 1") '(3))
    (check-equal? (run b "gender = 'male' and name.exists()") '(#t))
    (check-equal? (run b "nope()") "fhirpath: unknown function nope()"))
  ;; an ir-if (FHIRPath's lowering makes none: iif is a lazy call) run by both back ends: the test
  ;; a Truth, each branch taken when it should be
  (define (if-program c)
    (expr-program '() 'Any (ir-if (ir-call 'fp.is-true (list (ir-lit c (ty-system 'Boolean) #f)) #f)
                                  (ir-lit 1 (ty-system 'Integer) #f) (ir-lit 2 (ty-system 'Integer) #f) #f)))
  (for ([b '(ir-tree ir-closure ir-chez)])
    (check-equal? ((program-direct b (if-program #t)) (list pat) (make-env (list pat))) '(1))
    (check-equal? ((program-direct b (if-program #f)) (list pat) (make-env (list pat))) '(2)))
  ;; the tier: a loop program's entry answers the same on its closures and, from the evaluation
  ;; asked for on, on its machine code; a program without a loop is not tiered
  (let* ([loop (lowered (parse-fhirpath "name.where(given.exists()).given") 'Patient)]
         [d (tiered-direct loop 3)]
         [want ((program-direct 'ir-closure loop) (list pat) (make-env (list pat)))])
    (for ([k (in-range 6)]) (check-equal? (d (list pat) (make-env (list pat))) want (format "evaluation ~a" k))))
  (parameterize ([current-tier-after 2])
    (define plain (lowered (parse-fhirpath "name.family") 'Patient))
    (check-eq? (program-direct 'ir-closure plain) (closure-compile (expr-program-expr plain))))
  ;; lowered once per AST and type
  (define ast (parse-fhirpath "name.given"))
  (check-eq? (lowered ast 'Patient) (lowered ast 'Patient))
  (check-not-eq? (lowered ast 'Patient) (lowered ast #f))
  ;; the generic route: a back end's compiled program, its results pushed to a sink
  (define-values (c by) (compile-program (lowered ast 'Patient) 'ir-closure))
  (check-equal? by 'ir-closure)
  (check-equal? (run-to-list c (cons (list pat) (make-env (list pat)))) '("Ann" "Bo")))
