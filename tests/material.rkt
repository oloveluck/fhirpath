#lang racket/base

;;; material.rkt — published material to evaluate FHIRPath over, as jobs (tests/bench.rkt times
;;; them, tests/evaluator-test.rkt compares the two evaluators on them). The caller has required the
;;; FHIR version's types first; the packages are given.
;;;   search-jobs      every SearchParameter of the packages over each example of one of its base
;;;                    types, a `|` branch at a time (the branches that pass the static check for
;;;                    the type) — what a store does to index a resource;
;;;   constraint-jobs  every constraint of an example's own StructureDefinition, at each element it
;;;                    is stated on — what the validator does;
;;;   suite-jobs       HL7's FHIRPath suite: each expression with its input.

(require racket/list racket/string xml
         (only-in fhir/package read-package)
         (only-in fhir/model/node fhir-type)
         (only-in fhir/model/registry type-registered?)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/serialize/read-json read-fhir-json)
         (only-in fhir/result/result ok? ok-value)
         (only-in "../parser/parse.rkt" parse-fhirpath)
         (only-in "../parser/ast.rkt" fp-binop? fp-binop-op fp-binop-lhs fp-binop-rhs)
         (only-in "../analyze.rkt" analyze)
         (only-in "../eval.rkt" eval-fhirpath))

(provide examples examples+json search-jobs union-search-jobs constraint-jobs suite-jobs)

(define (entry-json e) (if (pair? e) (cdr e) e))
(define (parsed text) (with-handlers ([exn:fail? (lambda (_) #f)]) (parse-fhirpath text)))
(define (node-of json) (let ([r (from-json json #:lenient? #t)]) (and (ok? r) (ok-value r))))

;; ---- the material -----------------------------------------------------------------------------
;; examples : (listof Node)   US Core's published examples of registered resource types
(define (examples guide) (map car (examples+json guide)))

;; examples+json : (listof (cons Node JSON))   each example with the JSON it was read from
(define (examples+json guide)
  (define-values (_m _r exs) (read-package guide))
  (for*/list ([e (in-list exs)] [j (in-value (entry-json e))]
              #:when (and (hash? j) (string? (hash-ref j 'resourceType #f))
                          (type-registered? (string->symbol (hash-ref j 'resourceType))))
              [n (in-value (node-of j))] #:when n)
    (cons n j)))

;; union-branches : ast -> (listof ast)   the operands of a top-level `|`
(define (union-branches ast)
  (if (and (fp-binop? ast) (eq? (fp-binop-op ast) 'union))
      (append (union-branches (fp-binop-lhs ast)) (union-branches (fp-binop-rhs ast)))
      (list ast)))

;; search-parameters : -> (hasheq type -> (listof ast))   for each base type, the branches of each
;; parameter's expression that pass the static check for it (as a store narrows them)
(define (search-parameters packages)
  (define table (make-hasheq))
  (for ([tgz (in-list packages)])
    (define-values (_m resources _e) (read-package tgz #:select (lambda (name) (regexp-match? #rx"SearchParameter-" name))))
    (for* ([e (in-list resources)] [r (in-value (entry-json e))]
           #:when (and (hash? r) (string? (hash-ref r 'expression #f)))
           [ast (in-value (parsed (hash-ref r 'expression)))] #:when ast
           [base (in-list (hash-ref r 'base '()))]
           [type (in-value (string->symbol base))] #:when (type-registered? type)
           [b (in-list (union-branches ast))]
           #:when (with-handlers ([exn:fail? (lambda (_) #f)]) (analyze b type #:strict? #f) #t))
      (hash-update! table type (lambda (bs) (cons b bs)) '())))
  table)

;; constraints : -> (hasheq type -> (listof (cons path-ast|#f expression-ast)))   each constraint of a
;; resource type's own definition with the element it is stated on (#f: the resource itself)
(define (constraints core)
  (define-values (_m resources _e) (read-package core #:select (lambda (name) (regexp-match? #rx"StructureDefinition-" name))))
  (for*/hasheq ([e (in-list resources)] [sd (in-value (entry-json e))]
                #:when (and (hash? sd) (equal? (hash-ref sd 'kind #f) "resource")
                            (equal? (hash-ref sd 'derivation #f) "specialization")))
    (define type (string->symbol (hash-ref sd 'type)))
    (values type
            (for*/list ([el (in-list (hash-ref (hash-ref sd 'snapshot (hasheq)) 'element '()))]
                        [path (in-value (hash-ref el 'path))]
                        #:unless (regexp-match? #rx"\\[x\\]" path)
                        [c (in-list (hash-ref el 'constraint '()))]
                        #:when (string? (hash-ref c 'expression #f))
                        #:unless (member (hash-ref c 'key) '("ele-1" "ext-1"))
                        [ast (in-value (parsed (hash-ref c 'expression)))] #:when ast)
              (define steps (cdr (string-split path ".")))
              (cons (and (pair? steps) (parsed (string-join steps "."))) ast)))))

;; suite-jobs : xml-file inputs-directory -> (listof (cons ast (listof Node)))   HL7's suite: each
;; expression and its input
(define (suite-jobs xml inputs-dir)
  (define doc (call-with-input-file xml read-xml))
  (define inputs (make-hash))
  (define (input file)
    (hash-ref! inputs file
               (lambda ()
                 (define p (build-path inputs-dir (regexp-replace #rx"[.]xml$" file ".json")))
                 (define n (and (file-exists? p) (node-of (call-with-input-file p read-fhir-json))))
                 (if n (list n) '()))))
  (define (attr e name) (for/first ([a (in-list (element-attributes e))] #:when (eq? (attribute-name a) name)) (attribute-value a)))
  (let loop ([x (document-element doc)])
    (cond [(and (element? x) (eq? (element-name x) 'test))
           (define ex (for/first ([c (in-list (element-content x))] #:when (and (element? c) (eq? (element-name c) 'expression))) c))
           (define text (and ex (apply string-append (for/list ([c (element-content ex)] #:when (pcdata? c)) (pcdata-string c)))))
           (define ast (and text (parsed text)))
           (if ast (list (cons ast (let ([f (attr x 'inputfile)]) (if f (input f) '())))) '())]
          [(element? x) (append-map loop (element-content x))]
          [else '()])))

;; ---- the jobs ---------------------------------------------------------------------------------
;; search-jobs : (listof Node) (listof package) -> (listof (cons Node ast))
(define (search-jobs nodes packages)
  (define params (search-parameters packages))
  (for*/list ([n (in-list nodes)] [b (in-list (hash-ref params (fhir-type n) '()))]) (cons n b)))

;; union-search-jobs : (listof Node) (listof package) -> (listof (cons Node ast))
;; every SearchParameter expression that is a union of branches rooted at resource types (FHIR's
;; way to write one parameter for several bases: `Patient.name | Practitioner.name`), WHOLE, over
;; each example of one of its bases — the branches rooted at another type select nothing
;; (analyze.rkt `union-branch`)
(define (union-search-jobs nodes packages)
  (define by-type (make-hasheq))
  (for ([tgz (in-list packages)])
    (define-values (_m resources _e) (read-package tgz #:select (lambda (name) (regexp-match? #rx"SearchParameter-" name))))
    (for* ([e (in-list resources)] [r (in-value (entry-json e))]
           #:when (and (hash? r) (string? (hash-ref r 'expression #f)))
           [ast (in-value (parsed (hash-ref r 'expression)))]
           #:when (and ast (> (length (union-branches ast)) 1))
           [base (in-list (hash-ref r 'base '()))]
           [type (in-value (string->symbol base))] #:when (type-registered? type)
           #:when (with-handlers ([exn:fail? (lambda (_) #f)]) (analyze ast type #:strict? #f) #t))
      (hash-update! by-type type (lambda (as) (if (member ast as) as (cons ast as))) '())))
  (for*/list ([n (in-list nodes)] [ast (in-list (hash-ref by-type (fhir-type n) '()))]) (cons n ast)))

;; constraint-jobs : (listof Node) core-package -> (listof (vector root focus ast))
;; a constraint's foci are found here, once (the validator has them from its walk)
(define (constraint-jobs nodes core)
  (define rules (constraints core))
  (for*/list ([n (in-list nodes)] [c (in-list (hash-ref rules (fhir-type n) '()))]
              [f (in-list (if (car c)
                              (with-handlers ([exn:fail? (lambda (_) '())]) (eval-fhirpath (car c) (list n) #:strict? #f))
                              (list n)))])
    (vector n f (cdr c))))
