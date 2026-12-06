#lang racket/base

;;; evaluator-harness.rkt — the compiled evaluator against the tree walker, result by result.
;;;
;;; The tree walker (`fp-eval/tree`) is the reference; the compiled evaluator (`fp-eval/compiled`)
;;; and the procedure a consumer holds (`fhirpath-procedure`) must give the SAME outcome everywhere:
;;; the same items (equal?) or the same error (its message). An Outcome is (list 'value items) or
;;; (list 'error message). The caller has required the FHIR version's types.

(require rackunit racket/list
         (only-in fhir/model/node fhir? fhir-type)
         (only-in "../analyze.rkt" analyze)
         (only-in "../environment.rkt" make-env)
         (only-in "../eval.rkt" fp-eval/tree fp-eval/compiled fhirpath-procedure eval-fhirpath))

(provide compare-evaluators)

(define (outcome thunk)
  (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))]) (list 'value (thunk))))

;; reference : ast roots externals check -> Outcome   the walker, as eval-fhirpath runs an
;; expression: the static pass (check 'strict or 'lenient) over a single node, then the evaluation
(define (reference ast roots externals check)
  (outcome (lambda ()
             (when (and check (pair? roots) (null? (cdr roots)) (fhir? (car roots)))
               (analyze ast (fhir-type (car roots)) #:strict? (eq? check 'strict)))
             (fp-eval/tree ast roots (make-env roots #:externals externals)))))

;; compare-evaluators : name (listof (list ast roots externals check)) -> void
;; every job by the walker, by the compiled evaluator, by a fresh procedure and by that procedure
;; a second time (its caches warm), and through eval-fhirpath
(define (compare-evaluators name jobs #:mostly-values? [mostly-values? #t])
  (define procedures (make-hasheq))
  (define bad
    (for*/list ([j (in-list jobs)]
                [ast (in-value (car j))] [roots (in-value (cadr j))] [ext (in-value (caddr j))] [check (in-value (cadddr j))]
                [ref (in-value (reference ast roots ext check))]
                [run (in-value (hash-ref! procedures (cons ast check) (lambda () (fhirpath-procedure ast check))))]
                [other (in-list
                        (list (cons 'compiled
                                    (outcome (lambda ()
                                               (when (and check (pair? roots) (null? (cdr roots)) (fhir? (car roots)))
                                                 (analyze ast (fhir-type (car roots)) #:strict? (eq? check 'strict)))
                                               (fp-eval/compiled ast roots (make-env roots #:externals ext)))))
                              (cons 'procedure (outcome (lambda () (run roots ext))))
                              (cons 'procedure-again (outcome (lambda () (run roots ext))))
                              (cons 'eval-fhirpath
                                    (if check
                                        (outcome (lambda () (eval-fhirpath ast roots #:externals ext #:strict? (eq? check 'strict))))
                                        ref))))]
                #:unless (equal? (cdr other) ref))
      (list (car other) ast ref (cdr other))))
  (printf "  evaluator differential, ~a: ~a expressions over their inputs, ~a differ\n" name (length jobs) (length bad))
  (for ([b (in-list (take bad (min 5 (length bad))))])
    (printf "    ~a ~s\n      tree: ~s\n      got:  ~s\n" (car b) (cadr b) (caddr b) (cadddr b)))
  (check-equal? (length bad) 0 (format "~a: an evaluator differs from the tree walker" name))
  ;; the comparison is not vacuous: most jobs answer values, not errors
  (when mostly-values?
   (check-true (> (count (lambda (j) (eq? 'value (car (reference (car j) (cadr j) (caddr j) (cadddr j))))) (take jobs (min 200 (length jobs))))
                 (quotient (min 200 (length jobs)) 2)))))
