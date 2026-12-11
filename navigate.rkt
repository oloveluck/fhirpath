#lang racket/base

;;; navigate.rkt — member navigation over typed nodes, driven by the registry schema.
;;;
;;; The typed node already holds typed children (primitive newtypes / nested nodes), so a direct
;;; field is just a hash lookup. The schema is consulted for the `value[x]` CHOICE rule (bare
;;; `value`/`deceased` resolve to the present `valueQuantity`/`deceasedBoolean`, keeping their branch
;;; type) and for `children()`/`descendants()`. Navigating a primitive reaches its `extension`/`id`.

(require racket/contract
         racket/list
         (submod "error.rkt" unchecked)
         (only-in fhir/model/node fhir? fhir-type)
         (only-in (submod fhir/model/node unchecked) fhir-fields fhir-ref)
         (only-in fhir/model/base primitive-type? element-extension element-id)
         (only-in (submod "value.rkt" unchecked) typeinfo? typeinfo-namespace typeinfo-name)
         (only-in (submod "types.rkt" unchecked) fhir-ancestors registry-memo)
         (only-in fhir/model/registry type-schema-of type-registered?)
         (only-in fhir/model/schema
                  type-schema-parent type-schema-fields schema-field-name schema-field-choice-base))

(provide
 (contract-out #:unprotected-submodule unchecked
  [navigate       (-> list? symbol? list?)]        ; a collection . member -> a collection
  [navigator      (-> symbol? (-> list? list?))]   ; navigate for one member name, made once per step
  [node-children  (-> any/c list?)]                ; all immediate children (for children()/descendants)
  ;; what a step `name` does of a node of `type` that holds no field of that name: the node itself
  ;; ('self), an error ('foreign), or the choice members to read
  [absent-plan    (-> symbol? symbol? (or/c 'self 'foreign (listof symbol?)))]
  [defined-names  (-> symbol? (listof symbol?))]   ; a type's element names, in its definition's order
  [all-schema-fields (-> symbol? (listof any/c))]
  [choice-members-for (-> symbol? symbol? (listof symbol?))] ; a choice element's member keys (value -> valueQuantity …)
  [element-name-of (-> symbol? symbol? symbol?)]   ; a field key as FHIRPath names it (valueQuantity -> value)
  [resource-type-name? (-> symbol? boolean?)]))    ; a registered resource type's name
;; In-package callers require (submod "navigate.rkt" unchecked): the same names without their
;; contracts (the contracts are for callers outside the package).
;; The IR's input protocol (ir/input.rkt) reads a node's fields as navigation does:
(module+ unchecked (provide field-values field-raw navigator/item no-field listify))

(define (navigate coll name)
  (append-map (lambda (item) (navigate-one item name)) coll))

(define (navigate-one item name)
  (cond
    [(fhir? item)
     (define type (fhir-type item))
     (define held (fhir-ref item name no-field))
     (cond
       [(not (eq? held no-field)) (listify held)]
       ;; resource-root self-reference: `Patient.name` where the focus IS a Patient — or is a
       ;; SUBTYPE of the named type: `Resource.meta.lastUpdated` / `DomainResource.text` on a
       ;; Condition (FHIR's own SearchParameters and invariants are written this way)
       [(or (eq? name type) (and (memq name (fhir-ancestors type)) (memq (quote Resource) (fhir-ancestors name))))
        (list item)]
       ;; a leading resource-type name that doesn't match the context is a semantic error (HL7's
       ;; testSimpleWithWrongContext) — except as the head of a `|` operand, which eval.rkt
       ;; evaluates as a selection by type (`union-branch`) and never brings here
       [(resource-type-name? name) (fp-error 'semantic (format "~a is not the context (~a)" name type))]
       [else
        ;; value[x] choice: collect present expanded members whose choice-base is `name`.
        ;; Otherwise absent -> empty (runtime navigation is lenient; unknown-element detection is
        ;; a static concern handled by analyze.rkt against the known root type).
        (append-map (lambda (m) (field-values item m)) (choice-members-for type name))])]
    [(primitive-type? item)
     (case name
       [(extension) (element-extension item)]
       [(id) (let ([i (element-id item)]) (if i (list i) '()))]
       [else '()])]
    [(typeinfo? item)
     (case name [(namespace) (list (typeinfo-namespace item))] [(name) (list (typeinfo-name item))] [else '()])]
    [else '()]))

(define (listify v) (if (list? v) v (list v)))

;; navigator : Symbol -> (Coll -> Coll)   `navigate` for one member name, as a step of a compiled
;; path keeps it. What a node that does NOT hold the name answers depends only on the node's type
;; (the name is the type itself or an ancestor; another resource type; a choice element's members;
;; nothing), so the step remembers that Plan for the last type it met — an inline cache. A path
;; walks one type item after item, and most steps of a search parameter find nothing: this is the
;; common case. The cache is one pair, replaced whole (two threads may share a step).
;; A Plan is 'self | 'foreign | (listof Symbol) — the choice members to read, possibly none
(define (navigator name)
  (define step (navigator/item name))
  (lambda (coll)
    (cond [(null? coll) '()]
          [(null? (cdr coll)) (listify (step (car coll)))]
          [else (append-map (lambda (item) (listify (step item))) coll)])))

;; navigator/item : Symbol -> (Item -> R)   the same step of ONE item, its answer as the node holds
;; it: an R is a Coll, or one item standing for the collection of it (no item is a pair or '()). A
;; field of one value is answered without a list made around it (ir/closure.rkt's unboxed mode).
(define (navigator/item name)
  ;; (type . Plan) of the last type met, and the Plans of every type met (a step of descendants()
  ;; meets many types in turn: with the last type alone, each item of another type asked the
  ;; registry again — a fifth of `descendants().linkId`). Each is replaced whole (two threads may
  ;; share a step); the table is emptied at 64 types.
  (define cache (cons #f '()))
  (define plans (hasheq))
  (define (plan type)
    (define c cache)
    (cond [(eq? (car c) type) (cdr c)]
          [else
           (define known (hash-ref plans type #f))
           (define p (or known (absent-plan type name)))
           (unless known (set! plans (hash-set (if (< (hash-count plans) 64) plans (hasheq)) type p)))
           (set! cache (cons type p))
           p]))
  (lambda (item)
    (cond
      [(fhir? item)
       (define held (fhir-ref item name no-field))
       (cond
         [(not (eq? held no-field)) held]
         [else
          (define p (plan (fhir-type item)))
          (cond [(null? p) '()]
                [(eq? p 'self) item]
                [(eq? p 'foreign) (fp-error 'semantic (format "~a is not the context (~a)" name (fhir-type item)))]
                [(null? (cdr p)) (field-raw item (car p))]
                [else (append-map (lambda (m) (field-values item m)) p)])])]
      [else (navigate-one item name)])))

;; absent-plan : Symbol Symbol -> Plan   what `navigate-one` does for a node of `type` that does not
;; hold `name`, in its order
(define (absent-plan type name)
  (cond [(or (eq? name type) (and (memq name (fhir-ancestors type)) (memq 'Resource (fhir-ancestors name)))) 'self]
        [(resource-type-name? name) 'foreign]
        [else (choice-members-for type name)]))

;; A step asks a node for ONE field (`fhir-ref`, without its contract: one lookup, where
;; `fhir-has?` then `fhir-ref` through fhir/model/node's contracts were about a quarter of
;; evaluating the core constraints — CLAUDE.md, "Contracts at the boundary"). A node read
;; leniently reads that field alone from its JSON (fhir/model/node, a Reader): a path that takes
;; two of a resource's elements no longer reads them all.
(define no-field (string->uninterned-symbol "no-field"))
;; field-values : Node Symbol -> Coll   a field's values; none when it is absent
(define (field-values item name)
  (define held (fhir-ref item name no-field))
  (if (eq? held no-field) '() (listify held)))
;; field-raw : Node Symbol -> R   a field's value as the node holds it; none when it is absent
(define (field-raw item name)
  (define held (fhir-ref item name no-field))
  (if (eq? held no-field) '() held))

;; all-schema-fields : Symbol -> (listof schema-field)
;; every schema-field of a type, climbing generated ancestors (constraint types, etc.); worked out
;; once per type
(define all-schema-fields
  (registry-memo
   (lambda (type)
     (let loop ([t type] [acc '()])
       (define sch (type-schema-of t))
       (if (not sch) acc (loop (type-schema-parent sch) (append acc (type-schema-fields sch))))))))

;; defined-names : Symbol -> (listof Symbol)   a type's element names in the order of its
;; definition: what every resource or element inherits first (the framework's fields, which the
;; schemas do not list), then the type's own, an ancestor's before a descendant's
(define inherited-names '(id meta implicitRules language text contained extension modifierExtension))
(define defined-names
  (registry-memo
   (lambda (type)
     (define own
       (let loop ([t type] [acc '()])
         (define sch (type-schema-of t))
         (if (not sch) acc (loop (type-schema-parent sch) (append (map schema-field-name (type-schema-fields sch)) acc)))))
     ;; a type may define an element of an inherited name itself (CodeableConcept.text): once, in its own place
     (append (filter (lambda (n) (not (memq n own))) inherited-names) own))))

;; resource-type-name? : Symbol -> Boolean   a registered resource type's name (Capitalized; distinct
;; from lowercase element names); asked at every step a node does not hold, so once per name
;; while the registry is what it was
(define resource-type-name?
  (registry-memo
   (lambda (name) (and (type-registered? name) (memq 'Resource (fhir-ancestors name)) #t))))

;; choice-members : Symbol -> (hasheq Symbol -> (listof Symbol))
;; a type's choice elements: base name -> its expanded members, in schema order (value ->
;; valueQuantity valueString …). Asked for every name a node does not hold, so it is a table per
;; type (it was a scan of every field of the type per miss).
(define choice-members
  (registry-memo
   (lambda (type)
     (for/fold ([h (hasheq)]) ([f (in-list (reverse (all-schema-fields type)))])
       (define base (schema-field-choice-base f))
       (if base (hash-update h base (lambda (ms) (cons (schema-field-name f) ms)) '()) h)))))

;; choice-members-for : Symbol Symbol -> (listof Symbol)
(define (choice-members-for type name) (hash-ref (choice-members type) name '()))

;; element-name-of : Symbol Symbol -> Symbol   the name FHIRPath gives the element a node holds
;; under a key: a choice member (`valueQuantity`) is its choice element (`value`), else the key
(define element-name-of
  (let ([by-type
         (registry-memo
          (lambda (type)
            (for/hasheq ([f (in-list (all-schema-fields type))] #:when (schema-field-choice-base f))
              (values (schema-field-name f) (schema-field-choice-base f)))))])
    (lambda (type key) (hash-ref (by-type type) key key))))

;; all immediate child values of an item (nodes -> every present field value; primitives -> its
;; extensions). FHIRPath leaves the order of children() undefined; here it is the order the
;; type's definition gives its elements (what HL7's Java engine answers too), then any field the
;; type does not define — never the order of a hash walk, which could differ from run to run.
(define (node-children item)
  (cond
    [(fhir? item)
     (define fields (fhir-fields item))
     (cond
       [(eqv? (hash-count fields) 0) '()]
       [else
        ;; each field the node holds is placed by its position in the definition (a node holds a few
        ;; of its type's many elements: one look-up a field held, where a walk of the definition's
        ;; names asked the node for each of them); `held` is kept with the last position first
        (define pos (positions (fhir-type item)))
        (define-values (held others)
          (for/fold ([held '()] [others '()]) ([(k v) (in-hash fields)])
            (define p (hash-ref pos k #f))
            (if p (values (placed p v held) others) (values held (cons k others)))))
        (define after
          (if (null? others)
              '()
              (append-map (lambda (k) (listify (hash-ref fields k))) (sort others symbol<?))))
        (for/fold ([acc after]) ([h (in-list held)])
          (define v (cdr h))
          (cond [(pair? v) (append v acc)] [(null? v) acc] [else (cons v acc)]))])]
    [(primitive-type? item) (element-extension item)]
    [else '()]))

;; positions : Symbol -> (hasheq Symbol -> Index)   where each element stands in a type's definition
(define positions
  (registry-memo
   (lambda (type)
     (for/fold ([h (hasheq)]) ([n (in-list (defined-names type))] [i (in-naturals)])
       (if (hash-has-key? h n) h (hash-set h n i))))))
;; placed : Index Value (listof (cons Index Value)) -> (listof (cons Index Value))   into a short
;; list kept with the greatest position first
(define (placed p v held)
  (cond [(or (null? held) (> p (caar held))) (cons (cons p v) held)]
        [else (cons (car held) (placed p v (cdr held)))]))

;; node-children/definition : Item -> (listof Item)   node-children as it is defined (the walk
;; above is held to it in the test): the defined fields held, in order, then the others by name
(define (node-children/definition item)
  (cond
    [(fhir? item)
     (define fields (fhir-fields item))
     (define defined (defined-names (fhir-type item)))
     (define (values-of k) (listify (hash-ref fields k)))
     (append (append-map values-of (filter (lambda (k) (hash-has-key? fields k)) defined))
             (append-map values-of
                         (sort (filter (lambda (k) (not (memq k defined))) (hash-keys fields)) symbol<?)))]
    [(primitive-type? item) (element-extension item)]
    [else '()]))

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fhir/model/node fhir))
  ;; a choice element's members, in schema order; a name that is no choice base has none
  (check-not-false (memq 'valueQuantity (choice-members-for 'Observation 'value)))
  (check-not-false (memq 'deceasedBoolean (choice-members-for 'Patient 'deceased)))
  (check-equal? (choice-members-for 'Patient 'name) '())
  (check-equal? (choice-members-for 'NoSuchType 'value) '())
  (check-equal? (choice-members-for 'Observation 'value)
                (for/list ([f (in-list (all-schema-fields 'Observation))]
                           #:when (eq? (schema-field-choice-base f) 'value))
                  (schema-field-name f)))
  ;; children() in the definition's order, whatever order the fields were given in
  (check-equal? (node-children (fhir 'Reference (hasheq 'display "Amy" 'reference "Patient/a" 'id "r1")))
                '("r1" "Patient/a" "Amy"))
  (check-equal? (take (defined-names 'Patient) 4) '(id meta implicitRules language))
  (check-not-false (memq 'birthDate (defined-names 'Patient)))
  (check-equal? (node-children (fhir 'CodeableConcept (hasheq 'text "t" 'coding (list (fhir 'Coding (hasheq 'code "c"))))))
                (list (fhir 'Coding (hasheq 'code "c")) "t"))
  ;; the walk is its definition: over every node of the suite's inputs (read leniently), and over
  ;; nodes with a field the type does not define, an empty list, and fields given out of order
  (let ()
    (local-require racket/runtime-path json (only-in fhir/serialize/from-json from-json) (only-in fhir/result/result ok? ok-value))
    (define inputs (build-path (let-values ([(dir _n _d) (split-path (variable-reference->module-source (#%variable-reference)))]) dir) "tests" "inputs"))
    (define compared
      (for/sum ([f (in-list (directory-list inputs #:build? #t))] #:when (regexp-match? #rx"[.]json$" (path->string f)))
        (define r (from-json (call-with-input-file f read-json) #:lenient? #t))
        (let walk ([item (and (ok? r) (ok-value r))])
          (cond [(not item) 0]
                [else (define children (node-children item))
                      (check-equal? children (node-children/definition item))
                      (add1 (for/sum ([c (in-list children)]) (walk c)))]))))
    (check-true (> compared 500) (format "~a nodes compared" compared))
    (for ([n (list (fhir 'Reference (hasheq 'zzz 1 'display "Amy" 'aaa (list 2 3) 'reference "Patient/a"))
                   (fhir 'CodeableConcept (hasheq 'coding '() 'text "t"))
                   (fhir 'CodeableConcept (hasheq))
                   (fhir 'NoSuchType (hasheq 'b 1 'a 2)))])
      (check-equal? (node-children n) (node-children/definition n))))
  (check-true (resource-type-name? 'Patient))
  (check-false (resource-type-name? 'HumanName))
  (check-false (resource-type-name? 'name))
  ;; navigation: a present field, a choice base, a type's own name, another type's name
  (define obs (fhir 'Observation (hasheq 'status "final" 'valueString "x")))
  (check-equal? (navigate (list obs) 'status) '("final"))
  (check-equal? (navigate (list obs) 'value) '("x"))
  (check-equal? (navigate (list obs) 'Observation) (list obs))
  (check-equal? (navigate (list obs) 'Resource) (list obs))
  (check-equal? (navigate (list obs) 'subject) '())
  (check-exn #rx"Patient is not the context" (lambda () (navigate (list obs) 'Patient)))
  ;; a navigator is navigate for its name, whatever types it meets in turn
  (define pat (fhir 'Patient (hasheq 'active #t 'deceasedBoolean #f)))
  (for ([name '(status value Observation Resource subject active deceased Patient DomainResource)])
    (define nav (navigator name))
    (for ([coll (list (list obs) (list pat) (list obs pat obs) '() (list "text" 7))])
      (define (answer f) (with-handlers ([exn:fp? exn-message]) (f)))
      (check-equal? (answer (lambda () (nav coll))) (answer (lambda () (navigate coll name)))
                    (format "~a over ~a" name coll)))))
