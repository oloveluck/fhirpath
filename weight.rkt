#lang racket/base

;;; weight.rkt — the item weight of a code: what `weight()` answers (FHIR R5's FHIRPath function,
;;; `ordinal()` before it; the Structured Data Capture guide defines it for R4 forms, "Using
;;; Expressions": scoring a questionnaire is `answer.value.weight().sum()`).
;;;
;;; The guide's order, which this follows:
;;;   1. the element's own `itemWeight` (or the older `ordinalValue`) extension;
;;;   2. for a Coding, the form's: an `answerOption` holding that coding with the extension, or a
;;;      concept of a value set the form contains (in its compose, or in its expansion as the
;;;      `itemWeight` property) — the form is the `%questionnaire` the caller gave;
;;;   3. the code system's: the concept's `itemWeight` property (FHIR's
;;;      `http://hl7.org/fhir/concept-properties#itemWeight`), or the extension on the concept.
;;; "If the type is other than code or Coding or no weight is defined for the context element, the
;;; result SHALL be an empty set. If the FHIRPath engine is unable to resolve the corresponding
;;; value set, code system or questionnaire options, it SHOULD cause the expression to fail": so a
;;; coding whose code system is not at hand is `'unresolved` (the caller's error), and one whose
;;; code system is there and states no weight is #f (nothing).
;;;
;;; Everything here is over FHIR JSON. A code system is found by its url in `current-data-source`,
;;; among the registered resources (fhir/registry), then in the packages in context.

(require racket/contract racket/list
         ;; concept-properties (R5's: `itemWeight` is R5's), generated from the core package
         (only-in fhir/core/r5/codes codes:concept-properties code:concept-properties)
         (only-in fhir/kernel/code-set code-system-of)
         fhir/data-source
         (only-in fhir/registry registered-resource)
         (only-in fhir/kernel/extension-definition extension-definition-url)
         (only-in fhir/questionnaire/sdc/extensions ext:itemWeight ext:ordinalValue)
         (only-in fhir/sd/sd-index resolve-canonical-raw))

(provide (contract-out
          [weight-urls (listof string?)]
          ;; extension-weight : element-json -> Real | #f   the weight its own extensions state
          [extension-weight (-> any/c (or/c real? #f))]
          ;; form-weights : Questionnaire system code -> (listof Real)   the distinct weights the
          ;; form states for the coding (its answer options, its contained value sets)
          [form-weights (-> hash? (or/c string? #f) string? (listof real?))]
          ;; code-system-weight : system code -> Real | #f | 'unresolved
          [code-system-weight (-> string? string? (or/c real? #f 'unresolved))]))

;; `itemWeight`, and `ordinalValue` (the name it had before), by their definitions in the
;; Structured Data Capture guide's catalogue (generated from the guide's package and the packages
;; it is built on: the foundation's questionnaire/sdc/extensions.rkt). No url is written here.
(define weight-urls (list (extension-definition-url ext:itemWeight) (extension-definition-url ext:ordinalValue)))
(define weight-property
  (string-append (code-system-of codes:concept-properties (code:concept-properties "itemWeight"))
                 "#" (code:concept-properties "itemWeight")))

(define (listed j k) (let ([v (if (hash? j) (hash-ref j k '()) '())]) (if (list? v) (filter hash? v) '())))

(define (extension-weight j)
  (for/or ([e (in-list (listed j 'extension))])
    (and (member (hash-ref e 'url #f) weight-urls)
         (let ([v (or (hash-ref e 'valueDecimal #f) (hash-ref e 'valueInteger #f))]) (and (real? v) v)))))

;; same-coding? : Coding system code -> Boolean   (a coding that names no system is the code alone)
(define (same-coding? c system code)
  (and (hash? c) (equal? (hash-ref c 'code #f) code)
       (or (not system) (not (hash-ref c 'system #f)) (equal? (hash-ref c 'system #f) system))))

(define (form-weights form system code)
  (define from-options
    (let walk ([j form])
      (append
       (for/list ([o (in-list (listed j 'answerOption))]
                  #:when (and (same-coding? (hash-ref o 'valueCoding #f) system code)
                              (or (extension-weight o) (extension-weight (hash-ref o 'valueCoding #f)))))
         (or (extension-weight o) (extension-weight (hash-ref o 'valueCoding #f))))
       (append-map walk (listed j 'item)))))
  (define from-value-sets
    (for*/list ([vs (in-list (listed form 'contained))]
                #:when (equal? (hash-ref vs 'resourceType #f) "ValueSet")
                [include (in-list (listed (hash-ref vs 'compose (hasheq)) 'include))]
                #:when (or (not system) (equal? (hash-ref include 'system #f) system))
                [concept (in-list (listed include 'concept))]
                #:when (and (equal? (hash-ref concept 'code #f) code) (extension-weight concept)))
      (extension-weight concept)))
  ;; an expansion's entry states it as a property (R5's `contains.property`; in R4 the extension
  ;; that carries it over), or by the extension itself
  (define from-expansions
    (for*/list ([vs (in-list (listed form 'contained))]
                #:when (equal? (hash-ref vs 'resourceType #f) "ValueSet")
                [entry (in-list (expansion-entries (listed (hash-ref vs 'expansion (hasheq)) 'contains)))]
                #:when (and (same-coding? entry system code) (or (extension-weight entry) (property-weight entry))))
      (or (extension-weight entry) (property-weight entry))))
  (remove-duplicates (append from-options from-value-sets from-expansions) =))

;; expansion-entries : (listof contains) -> (listof contains)   at every depth
(define (expansion-entries entries)
  (append* (for/list ([e (in-list entries)]) (cons e (expansion-entries (listed e 'contains))))))

(define carried-property "http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property")

;; property-weight : contains -> Real | #f   its `itemWeight` property
(define (property-weight entry)
  (define (number j) (let ([v (or (hash-ref j 'valueDecimal #f) (hash-ref j 'valueInteger #f))]) (and (real? v) v)))
  (or (for/or ([p (in-list (listed entry 'property))])
        (and (equal? (hash-ref p 'code #f) (code:concept-properties "itemWeight")) (number p)))
      (for/or ([e (in-list (listed entry 'extension))])
        (and (equal? (hash-ref e 'url #f) carried-property)
             (let ([parts (listed e 'extension)])
               (and (for/or ([x (in-list parts)]) (and (equal? (hash-ref x 'url #f) "code") (equal? (hash-ref x 'valueCode #f) (code:concept-properties "itemWeight"))))
                    (for/or ([x (in-list parts)]) (and (equal? (hash-ref x 'url #f) "value") (number x)))))))))

;; code-system-at : url -> CodeSystem | #f
(define (code-system-at url)
  (define (quietly thunk) (with-handlers ([exn:fail? (lambda (_) #f)]) (thunk)))
  (or (quietly (lambda ()
                 (for/first ([r (in-list ((data-source-all (current-data-source)) "CodeSystem"))]
                             #:when (equal? (hash-ref r 'url #f) url))
                   r)))
      (quietly (lambda () (registered-resource "CodeSystem" url)))
      (quietly (lambda () (resolve-canonical-raw "CodeSystem" url)))))

;; concept-of : CodeSystem code -> concept | #f   at any depth
(define (concept-of cs code)
  (let find ([concepts (listed cs 'concept)])
    (for/or ([c (in-list concepts)])
      (if (equal? (hash-ref c 'code #f) code) c (find (listed c 'concept))))))

(define (code-system-weight system code)
  (define cs (code-system-at system))
  (cond
    [(not cs) 'unresolved]
    [else
     ;; the property's code is whatever the code system calls it: the one whose uri is FHIR's, else
     ;; one named itemWeight
     (define names
       (cons (code:concept-properties "itemWeight")
             (for/list ([p (in-list (listed cs 'property))] #:when (equal? (hash-ref p 'uri #f) weight-property))
               (hash-ref p 'code #f))))
     (define concept (concept-of cs code))
     (and concept
          (or (for/or ([p (in-list (listed concept 'property))])
                (and (member (hash-ref p 'code #f) names)
                     (let ([v (or (hash-ref p 'valueDecimal #f) (hash-ref p 'valueInteger #f))]) (and (real? v) v))))
              (extension-weight concept)))]))

(module+ test
  (require rackunit)
  (define (ext n) (hasheq 'url (car weight-urls) 'valueDecimal n))
  (check-equal? (extension-weight (hasheq 'extension (list (ext 2)))) 2)
  (check-equal? (extension-weight (hasheq 'extension (list (hasheq 'url (cadr weight-urls) 'valueDecimal 1.5)))) 1.5)
  (check-false (extension-weight (hasheq 'code "a")))
  (check-false (extension-weight "a"))
  (define form
    (hasheq 'resourceType "Questionnaire"
            'contained (list (hasheq 'resourceType "ValueSet" 'id "vs"
                                     'compose (hasheq 'include (list (hasheq 'system "http://s"
                                                                             'concept (list (hasheq 'code "c" 'extension (list (ext 7)))))))))
            'item (list (hasheq 'linkId "g" 'type "group"
                                'item (list (hasheq 'linkId "q" 'type "choice"
                                                    'answerOption (list (hasheq 'valueCoding (hasheq 'system "http://s" 'code "a") 'extension (list (ext 0)))
                                                                        (hasheq 'valueCoding (hasheq 'system "http://s" 'code "b" 'extension (list (ext 3))))))
                                            (hasheq 'linkId "r" 'type "choice"
                                                    'answerOption (list (hasheq 'valueCoding (hasheq 'system "http://s" 'code "a") 'extension (list (ext 0)))
                                                                        (hasheq 'valueCoding (hasheq 'system "http://other" 'code "b") 'extension (list (ext 9))))))))))
  (check-equal? (form-weights form "http://s" "a") '(0) "the same weight in two questions is one weight")
  (check-equal? (form-weights form "http://s" "b") '(3) "the extension on the coding itself")
  (check-equal? (form-weights form "http://s" "c") '(7) "a contained value set's concept")
  (check-equal? (form-weights form #f "b") '(3 9) "with no system, every coding of the code")
  (check-equal? (form-weights form "http://s" "z") '())
  (define expanded
    (hasheq 'resourceType "Questionnaire"
            'contained (list (hasheq 'resourceType "ValueSet" 'id "vs"
                                     'expansion (hasheq 'contains
                                                        (list (hasheq 'system "http://s" 'code "a"
                                                                      'extension (list (hasheq 'url carried-property
                                                                                               'extension (list (hasheq 'url "code" 'valueCode "itemWeight")
                                                                                                                (hasheq 'url "value" 'valueDecimal 2)))))
                                                              (hasheq 'system "http://s" 'code "b" 'property (list (hasheq 'code "itemWeight" 'valueDecimal 3)))))))))
  (check-equal? (form-weights expanded "http://s" "a") '(2) "an expansion's entry, the property carried by R4's extension")
  (check-equal? (form-weights expanded "http://s" "b") '(3) "and as R5 writes it")
  (define cs
    (hasheq 'resourceType "CodeSystem" 'id "cs" 'url "http://example.org/cs"
            'property (list (hasheq 'code "w" 'uri weight-property 'type "decimal"))
            'concept (list (hasheq 'code "none")
                           (hasheq 'code "one" 'property (list (hasheq 'code "w" 'valueDecimal 1))
                                   'concept (list (hasheq 'code "inner" 'property (list (hasheq 'code "itemWeight" 'valueDecimal 2.5)))))
                           (hasheq 'code "ext" 'extension (list (ext 4))))))
  (parameterize ([current-data-source (resources->data-source (list cs))])
    (check-equal? (code-system-weight "http://example.org/cs" "one") 1)
    (check-equal? (code-system-weight "http://example.org/cs" "inner") 2.5 "a nested concept; the property by its usual name")
    (check-equal? (code-system-weight "http://example.org/cs" "ext") 4)
    (check-false (code-system-weight "http://example.org/cs" "none") "there, and it states no weight")
    (check-false (code-system-weight "http://example.org/cs" "absent"))
    (check-equal? (code-system-weight "http://example.org/nowhere" "x") 'unresolved)))
