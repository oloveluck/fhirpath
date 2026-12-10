#lang racket/base

;;; evaluator-test.rkt — the compiled evaluator against the tree walker (evaluator-harness.rkt),
;;; over FHIR R4: every R4 core and US Core SearchParameter branch over US Core's examples, every
;;; constraint of each example's StructureDefinition at its elements, and HL7's R4 suite, strict
;;; and lenient. Skipped (with a note) when fhir-spec is not installed.

(require racket/runtime-path
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in "../parser/parse.rkt" parse-fhirpath)
         "material.rkt" "evaluator-harness.rkt")

(define-runtime-path suite "vendor/tests-fhir-r4.xml")
(define-runtime-path inputs "inputs-r4")
(define core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))
(define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))

(define tests (suite-jobs suite inputs))
(compare-evaluators "HL7 R4 suite, strict" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) 'strict)))
(compare-evaluators "HL7 R4 suite, lenient" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) 'lenient)))
(check-step-types "HL7 R4 suite" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) #f)))
(check-effects "HL7 R4 suite" (for/list ([t (in-list tests)]) (list (car t) (cdr t) (hash) #f)))
(cond
  [(not (and core us-core)) (printf "evaluator-test: the package workloads are skipped (fhir-spec is not installed)\n")]
  [else
   (define pairs (examples+json us-core))
   (define nodes (map car pairs))
   (define json-of (for/hasheq ([p (in-list pairs)]) (values (car p) (cdr p))))
   ;; needs.rkt: an expression answers nothing in a resource without the keys it needs
   (check-needs "search parameters over US Core's examples" #:skipped-floor 5800
                (for/list ([j (in-list (search-jobs nodes (list core us-core)))])
                  (list (cdr j) (car j) (hash-ref json-of (car j)))))
   (compare-evaluators "search parameters over US Core's examples"
                       (for/list ([j (in-list (search-jobs nodes (list core us-core)))])
                         (list (cdr j) (list (car j)) (hash) #f)))
   ;; where's three-valued partition, over the search branches' collections (a third of them)
   (check-tlp "search parameters over US Core's examples"
              (for/list ([j (in-list (search-jobs nodes (list core us-core)))] [k (in-naturals)] #:when (zero? (modulo k 3)))
                (list (cdr j) (car j)))
              (map parse-fhirpath '("hasValue()" "extension.exists()" "$this = $this" "toString().length() > 4"
                                     "id.exists() or iif($this is string, true, {})")))
   ;; the multi-base expressions whole: a union whose branches are rooted at resource types, the
   ;; others' branches selecting nothing (the lowering applies `union-branch`; a mutant that drops it
   ;; was killed by no test of behaviour until these)
   (compare-evaluators "multi-base search expressions whole over US Core's examples"
                       (for/list ([j (in-list (union-search-jobs nodes (list core us-core)))])
                         (list (cdr j) (list (car j)) (hash) #f)))
   ;; the types the typed lowerings claim, held to the items that reach each step
   (check-step-types "search parameters over US Core's examples"
                     (for/list ([j (in-list (search-jobs nodes (list core us-core)))]) (list (cdr j) (list (car j)) (hash) #f)))
   (check-effects "search parameters over US Core's examples"
                  (for/list ([j (in-list (search-jobs nodes (list core us-core)))]) (list (cdr j) (list (car j)) (hash) #f)))
   (check-step-types "multi-base search expressions whole over US Core's examples"
                     (for/list ([j (in-list (union-search-jobs nodes (list core us-core)))]) (list (cdr j) (list (car j)) (hash) #f)))
   (check-effects "multi-base search expressions whole over US Core's examples"
                  (for/list ([j (in-list (union-search-jobs nodes (list core us-core)))]) (list (cdr j) (list (car j)) (hash) #f)))
   (compare-evaluators "constraints over US Core's examples"
                       (for/list ([j (in-list (constraint-jobs nodes core))])
                         (define root (list (vector-ref j 0))) (define focus (list (vector-ref j 1)))
                         (list (vector-ref j 2) focus (hash "resource" root "rootResource" root "context" focus) 'lenient)))
   (check-step-types "constraints over US Core's examples"
                     (for/list ([j (in-list (constraint-jobs nodes core))])
                       (define root (list (vector-ref j 0))) (define focus (list (vector-ref j 1)))
                       (list (vector-ref j 2) focus (hash "resource" root "rootResource" root "context" focus) #f)))
   (check-effects "constraints over US Core's examples"
                  (for/list ([j (in-list (constraint-jobs nodes core))])
                    (define root (list (vector-ref j 0))) (define focus (list (vector-ref j 1)))
                    (list (vector-ref j 2) focus (hash "resource" root "rootResource" root "context" focus) #f)))
   (check-effects "several inputs"
                  (for/list ([j (in-list (search-jobs nodes (list core us-core)))] [k (in-naturals)] #:when (zero? (modulo k 7)))
                    (list (cdr j) (list (car j) (list-ref nodes (modulo k (length nodes))) (car j)) (hash) #f)))
   ;; several inputs at once (no one type to seed the static pass): every search branch over every
   ;; example of its type together, and over two examples of different types
   (compare-evaluators "several inputs" #:mostly-values? #f      ; a path rooted at one type over another is an error
                       (for/list ([j (in-list (search-jobs nodes (list core us-core)))] [k (in-naturals)] #:when (zero? (modulo k 7)))
                         (list (cdr j) (list (car j) (list-ref nodes (modulo k (length nodes))) (car j)) (hash) 'lenient)))])
