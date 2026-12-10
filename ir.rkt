#lang racket/base

;;; ir.rkt — FHIRPath through the Core IR (fhir/ir; docs/core-ir.md phases 0 and 1).
;;;
;;; An expression is lowered (ir/lower.rkt: the AST to the level `core`, then lexical addresses)
;;; and run by a back end registered with fhir/ir/backend:
;;;   ir-tree      the reference: a match per form at every evaluation (ir/tree.rkt)
;;;   ir-closure   the same recursion compiled to closures once (ir/closure.rkt)
;;; Both run the catalogue's implementations (ir/catalogue.rkt: an entry per function of
;;; functions.rkt and per operator) and read data through the Input protocol (ir/input.rkt).
;;; FHIRPATH_EVALUATOR=ir-tree|ir-closure routes eval.rkt's entries (fp-eval, eval-fhirpath,
;;; fhirpath-procedure) through here; the default is still eval.rkt's own closure compiler.
;;;
;;; A lowered program is kept per AST (by identity) and focus type, and a back end's direct entry
;;; per program, both for as long as the type registry is what it was: a step's resolution and a
;;; `|` operand's rewriting rest on it.

(require racket/contract racket/match
         fhir/ir/ast fhir/ir/backend
         (only-in fhir/ir/check verify problem-where problem-message)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in fhir/model/registry type-registry-generation)
         "ir/catalogue.rkt" "ir/lower.rkt"
         (only-in "ir/tree.rkt" tree-eval tree-supports?)
         (only-in "ir/closure.rkt" closure-compile closure-supports?))

(provide (contract-out
          [lowered       (-> any/c (or/c symbol? #f) expr-program?)]
          [ir-direct     (-> (or/c 'ir-tree 'ir-closure) any/c (or/c symbol? #f) procedure?)]
          [program-direct (-> (or/c 'ir-tree 'ir-closure) expr-program? procedure?)]
          [ir-evaluator? (-> any/c boolean?)]))

;; ir-evaluator? : Any -> Boolean   a name FHIRPATH_EVALUATOR may give an IR back end
(define (ir-evaluator? x) (and (memq x '(ir-tree ir-closure)) #t))

;; ---- the caches -------------------------------------------------------------------------------
(define generation -1)
(define lowerings (make-ephemeron-hasheq))   ; ast -> (hasheq type -> Program)
(define directs (make-ephemeron-hasheq))     ; Program -> (hasheq backend -> Direct)
(define (fresh!)
  (define now (type-registry-generation))
  (unless (eqv? generation now)
    (hash-clear! lowerings) (hash-clear! directs)
    (set! generation now)))

;; lowered : ast Symbol|#f -> Program   the expression lowered for a focus of this type, once, and
;; verified: a program that does not verify (fhir/ir/check with FHIRPath's dialect, every var
;; addressed, every step held to the type it names: fhir/ir/schema-check) is refused before it
;; runs — that is a fault of the lowering, never of the expression (`exn:fail`, naming the problems)
(define (lowered ast type)
  (fresh!)
  (define known (hash-ref lowerings ast #hasheq()))
  (or (hash-ref known type #f)
      (let ([p (lower-program ast type)])
        (define problems (verify p #:addressed? #t #:dialect fhirpath-dialect #:step-check fhir-step-problem))
        (unless (null? problems)
          (error 'fhirpath "the Core IR lowering of ~s (focus ~a) made a program that does not verify: ~a"
                 ast type (for/list ([pr (in-list problems)]) (format "~s: ~a" (problem-where pr) (problem-message pr)))))
        (hash-set! lowerings ast (hash-set known type p))
        p)))

;; A Direct is (Coll Env -> Coll): a back end's own in-process entry.
;; program-direct : Symbol Program -> Direct   once per program and back end
(define (program-direct name p)
  (fresh!)
  (define known (hash-ref directs p #hasheq()))
  (or (hash-ref known name #f)
      (let ([d (compiled-direct (let-values ([(c _by) (compile-program p name)]) c))])
        (hash-set! directs p (hash-set known name d))
        d)))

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

(define (closure-compile-program p)
  (define direct (closure-compile (expr-program-expr p)))
  (make-compiled (with-sink direct) #:direct direct))

(register-backend! (backend 'ir-tree tree-supports? tree-compile) #:reference? #t)
(register-backend! (backend 'ir-closure closure-supports? closure-compile-program))

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fhir/model/node fhir)
           (only-in "parser/parse.rkt" parse-fhirpath)
           (only-in "environment.rkt" make-env))
  (define pat (fhir 'Patient (hasheq 'gender "male" 'name (list (fhir 'HumanName (hasheq 'given (list "Ann" "Bo")))))))
  (define (run name text [type 'Patient])
    (with-handlers ([exn:fail? exn-message])
      ((ir-direct name (parse-fhirpath text) type) (list pat) (make-env (list pat)))))
  (for ([b '(ir-tree ir-closure)])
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
  (for ([b '(ir-tree ir-closure)])
    (check-equal? ((program-direct b (if-program #t)) (list pat) (make-env (list pat))) '(1))
    (check-equal? ((program-direct b (if-program #f)) (list pat) (make-env (list pat))) '(2)))
  ;; lowered once per AST and type
  (define ast (parse-fhirpath "name.given"))
  (check-eq? (lowered ast 'Patient) (lowered ast 'Patient))
  (check-not-eq? (lowered ast 'Patient) (lowered ast #f))
  ;; the generic route: a back end's compiled program, its results pushed to a sink
  (define-values (c by) (compile-program (lowered ast 'Patient) 'ir-closure))
  (check-equal? by 'ir-closure)
  (check-equal? (run-to-list c (cons (list pat) (make-env (list pat)))) '("Ann" "Bo")))
