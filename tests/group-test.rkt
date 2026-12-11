#lang racket/base

;;; tests/group-test.rkt — eval.rkt's `fhirpath-procedures` (ir/group.rkt: common parts of several
;;; expressions over one input computed once a run) held to the walker, expression by expression:
;;; every search branch of a resource's type over the resource as one group, every constraint of an
;;; element as one group, on each IR back end, every expression and only some of them; and the
;;; nodes read the same (an unknown key in every object of a copy: what each node records it left
;;; out, as each expression's own procedure reads it).

(require rackunit racket/list
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/model/node fhir? fhir-type)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/serialize/lenient node-drops)
         (only-in fhir/result/result ok-value)
         (only-in "../eval.rkt" fhirpath-procedures/evaluator fhirpath-procedure/evaluator)
         (only-in "../error.rkt" exn:fp? exn:fp-kind)
         "material.rkt" "evaluator-harness.rkt")

;; as-outcome : Coll|exn -> Outcome   the harness's form
(define (as-outcome v)
  (cond [(exn:fp? v) (list 'error (exn-message v) (exn:fp-kind v))]
        [(exn? v) (list 'error (exn-message v))]
        [else (list 'value v)]))

;; check-groups : String (listof (list (listof ast) roots externals check)) -> Void
(define (check-groups name groups)
  (define differ 0) (define jobs 0)
  (for* ([g (in-list groups)]
         [evaluator (in-list '(ir-tree ir-closure ir-chez))]
         [only? (in-list '(#f #t))])
    (define asts (car g)) (define roots (cadr g)) (define ext (caddr g)) (define check (cadddr g))
    (define only (and only? (for/vector ([i (in-range (length asts))]) (odd? i))))
    (define run (fhirpath-procedures/evaluator asts check evaluator))
    (define answers (run roots ext only))
    (define again (run roots ext only))
    (for ([a (in-list asts)] [v (in-vector answers)] [w (in-vector again)] [i (in-naturals)])
      (set! jobs (add1 jobs))
      (define expected (if (and only (not (vector-ref only i))) #f (run-arm 'tree (list a roots ext check))))
      (define got (and v (as-outcome v)))
      (unless (and (equal? expected got) (equal? got (and w (as-outcome w))))
        (set! differ (add1 differ))
        (when (< differ 5) (eprintf "~a: ~s over ~a: ~s, the walker ~s\n" name a evaluator got expected)))))
  (printf "  ~a: ~a groups, ~a answers, ~a differ\n" name (length groups) jobs differ)
  (check-equal? differ 0 name))

;; check-group-reads : String (listof (list (listof ast) json)) -> Void   over copies of the resources
;; with an unknown key in every object, each expression's reads by the group are its own procedure's
(define (check-group-reads name groups)
  (define (spoiled j)
    (cond [(hash? j) (for/fold ([h (hash-set j 'zzzUnknown 1)]) ([(k v) (in-hash j)]) (hash-set h k (spoiled v)))]
          [(list? j) (map spoiled j)]
          [else j]))
  (define (read-by f json)
    (define node (ok-value (from-json (spoiled json) #:lenient? #t)))
    (with-handlers ([exn:fail? void]) (f (list node)))
    (node-drops node #:read-only? #t))
  (define differ
    (for/sum ([g (in-list groups)])
      (define asts (car g)) (define json (cadr g))
      (define group (fhirpath-procedures/evaluator asts #f 'ir-closure))
      (define alone (for/list ([a (in-list asts)]) (fhirpath-procedure/evaluator a #f 'ir-closure)))
      (if (equal? (read-by (lambda (r) (group r)) json)
                  (read-by (lambda (r) (for ([p (in-list alone)]) (with-handlers ([exn:fail? void]) (p r)))) json))
          0 1)))
  (printf "  ~a: reads of ~a groups, ~a differ\n" name (length groups) differ)
  (check-equal? differ 0 name))

(define core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))
(define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))
(cond
  [(not (and core us-core)) (printf "group-test: skipped (fhir-spec is not installed)\n")]
  [else
   (define pairs (examples+json us-core))
   (define nodes (map car pairs))
   (define json-of (for/hasheq ([p (in-list pairs)]) (values (car p) (cdr p))))
   ;; the search branches of each resource, one group a resource
   (define by-node (for/fold ([h (hasheq)]) ([j (in-list (search-jobs nodes (list core us-core)))])
                     (hash-update h (car j) (lambda (l) (cons (cdr j) l)) '())))
   (define search-groups (for/list ([(n asts) (in-hash by-node)]) (list (reverse asts) (list n) (hash) #f)))
   (check-groups "search branches, one group a resource" search-groups)
   (check-group-reads "search branches" (for/list ([g (in-list search-groups)]) (list (car g) (hash-ref json-of (car (cadr g))))))
   ;; the constraints of each element, one group an element
   (define by-focus (for/fold ([h (hasheq)]) ([j (in-list (constraint-jobs nodes core))])
                      (hash-update h (vector-ref j 1) (lambda (l) (cons j l)) '())))
   (check-groups "constraints, one group an element"
                 (for/list ([(focus js) (in-hash by-focus)])
                   (define root (list (vector-ref (car js) 0)))
                   (list (map (lambda (j) (vector-ref j 2)) (reverse js)) (list focus)
                         (hash "resource" root "rootResource" root "context" (list focus)) 'lenient)))])
