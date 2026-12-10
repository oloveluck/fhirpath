#lang racket/base

;;; evaluator-r5-test.rkt — the compiled evaluator against the tree walker (evaluator-harness.rkt)
;;; over HL7's R5 suite, strict and lenient (a process holds one FHIR version's types: R4's
;;; workloads are evaluator-test.rkt).

(require racket/runtime-path (only-in fhir/r5/schemas) "material.rkt" "evaluator-harness.rkt")

(define-runtime-path suite "vendor/tests-fhir-r5.xml")
(define-runtime-path inputs "inputs")

(define tests (suite-jobs suite inputs))
(compare-evaluators "HL7 R5 suite, strict" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) 'strict)))
(compare-evaluators "HL7 R5 suite, lenient" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) 'lenient)))
(check-step-types "HL7 R5 suite" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) #f)))
(check-effects "HL7 R5 suite" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) #f)))
