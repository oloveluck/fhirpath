#lang racket/base

;;; bench.rkt — what evaluating FHIRPath costs, for experiments on the evaluator (EXPERIMENTS.md).
;;;
;;; Three workloads over published material (tests/material.rkt), read as FHIR R4, each the way a
;;; consumer of this engine runs it:
;;;   search       every R4 core and US Core SearchParameter over each US Core example of one of its
;;;                base types, a `|` branch at a time, no static pass — what a store does to index
;;;                a resource (fhir-server's index extraction);
;;;   constraints  every constraint of the example's own StructureDefinition, at each element it is
;;;                stated on, with %resource/%rootResource/%context and the lenient static pass —
;;;                what the validator does (fhir-validation's invariants);
;;;   suite        HL7's R4 FHIRPath suite: each expression over its input, strict.
;;; Each is run through the entry a consumer holds: `fhirpath-procedure`, the expression made ready
;;; once. FHIRPATH_EXPERIMENT_OFF=PROCEDURE runs them as they were run before it existed (`fp-eval`
;;; over a `make-env`, `eval-fhirpath`), in the same build; FHIRPATH_EVALUATOR=tree is the walker.
;;; The search workload skips a branch the resource cannot answer (needs.rkt), as a store does;
;;; FHIRPATH_EXPERIMENT_OFF=NEEDS runs every branch.
;;; An outcome is a result's length or an error; each round's outcomes are summed into a checksum
;;; and every round must give the first round's, so a change that is fast and wrong fails the run.
;;;
;;;   racket tests/bench.rkt [rounds]        (default 7; the median round and the least are reported)
;;; FHIRPATH_EVALUATOR=ir-closure (or ir-tree) runs them through the Core IR (ir.rkt).

(require racket/list
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in "../environment.rkt" make-env)
         (only-in fhir/model/node fhir-type)
         (only-in "../eval.rkt" eval-fhirpath fp-eval fhirpath-procedure)
         (only-in "../needs.rkt" fhirpath-needs need-met?)
         "material.rkt")

(define core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))
(define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))
(define here (let-values ([(dir _n _d) (split-path (resolved-module-path-name (variable-reference->resolved-module-path (#%variable-reference))))]) dir))
(define procedures? (not (member "PROCEDURE" (regexp-split #rx"," (or (getenv "FHIRPATH_EXPERIMENT_OFF") "")))))

;; outcome : (-> Coll) -> Natural   the result's length; an error counts as 1,000,003
(define-syntax-rule (outcome e) (with-handlers ([exn:fail? (lambda (_) 1000003)]) (length e)))

;; ready : ast check -> procedure   the expression's procedure, one per AST
(define procedures (make-hasheq))
(define (ready ast check) (hash-ref! procedures ast (lambda () (fhirpath-procedure ast check))))

;; workloads : -> (listof (list name evaluations (-> checksum)))
(define (workloads)
  (define pairs (examples+json us-core))
  (define nodes (map car pairs))
  (define json-of (for/hasheq ([p (in-list pairs)]) (values (car p) (cdr p))))
  (define search (search-jobs nodes (list core us-core)))
  (define rules (constraint-jobs nodes core))
  (define tests (suite-jobs (build-path here "vendor" "tests-fhir-r4.xml") (build-path here "inputs-r4")))
  ;; a search job as a store holds it: the resource, its JSON, the branch's Need and its procedure
  (define search* (for/list ([j (in-list search)])
                    (vector (list (car j)) (hash-ref json-of (car j))
                            (fhirpath-needs (cdr j) (fhir-type (car j))) (ready (cdr j) #f))))
  (define rules* (for/list ([j (in-list rules)])
                   (define root (list (vector-ref j 0))) (define focus (list (vector-ref j 1)))
                   (vector focus (hash "resource" root "rootResource" root "context" focus) (ready (vector-ref j 2) 'lenient))))
  (define tests* (for/list ([t (in-list tests)]) (cons (cdr t) (ready (car t) 'strict))))
  (list
   (list "search" (length search)
         (if procedures?
             ;; a branch whose Need the resource's JSON does not meet selects nothing: not run
             (lambda () (for/sum ([j (in-list search*)])
                          (if (need-met? (vector-ref j 2) (vector-ref j 1))
                              (outcome ((vector-ref j 3) (vector-ref j 0)))
                              0)))
             (lambda () (for/sum ([j (in-list search)])
                          (define roots (list (car j)))
                          (outcome (fp-eval (cdr j) roots (make-env roots)))))))
   (list "constraints" (length rules)
         (if procedures?
             (lambda () (for/sum ([j (in-list rules*)]) (outcome ((vector-ref j 2) (vector-ref j 0) (vector-ref j 1)))))
             (lambda () (for/sum ([j (in-list rules)])
                          (define root (list (vector-ref j 0)))
                          (define focus (list (vector-ref j 1)))
                          (outcome (eval-fhirpath (vector-ref j 2) focus #:strict? #f
                                                  #:externals (hash "resource" root "rootResource" root "context" focus)))))))
   (list "suite" (length tests)
         (if procedures?
             (lambda () (for/sum ([t (in-list tests*)]) (outcome ((cdr t) (car t)))))
             (lambda () (for/sum ([t (in-list tests)]) (outcome (eval-fhirpath (car t) (cdr t)))))))))

;; a round runs a workload `passes` times and reports one pass (a pass is a few milliseconds: too
;; short to time alone on a machine with neighbours)
(define passes 20)
;; cpu : -> milliseconds   this process's CPU time outside garbage collection: what the work
;; costs, not how long a machine with neighbours took to get to it (wall time varied by a third
;; between two runs of one build)
(define (cpu) (- (current-process-milliseconds) (current-gc-milliseconds)))

(module+ main
  (define rounds (let ([a (current-command-line-arguments)]) (if (pair? (vector->list a)) (string->number (vector-ref a 0)) 7)))
  (cond
    [(not (and core us-core)) (printf "bench: fhir-spec is not installed\n")]
    [else
     (for ([w (in-list (workloads))])
       (define run (caddr w))
       (define first-sum (run))                      ; the first round reads the lazy nodes
       (define times
         (for/list ([_ (in-range rounds)])
           (collect-garbage)
           (define t0 (cpu))
           (define sum (for/last ([_ (in-range passes)]) (run)))
           (define t (/ (- (cpu) t0) (exact->inexact passes)))
           (unless (= sum first-sum) (error 'bench "~a: a round answered ~a, the first ~a" (car w) sum first-sum))
           t))
       (define median (list-ref (sort times <) (quotient rounds 2)))
       (define least (apply min times))
       (printf "~a: ~a evaluations, median ~a ms, ~a µs each; least ~a µs each (checksum ~a)\n"
               (car w) (cadr w) (real->decimal-string median 1)
               (real->decimal-string (/ (* 1000 median) (max 1 (cadr w))) 2)
               (real->decimal-string (/ (* 1000 least) (max 1 (cadr w))) 3) first-sum))]))
