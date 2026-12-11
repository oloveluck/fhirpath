#lang racket/base

;;; types.rkt — the FHIRPath type system: is / as / ofType / type().
;;;
;;; FHIR type ancestry is read from the registry (type-schema-parent chain), extended with a
;;; hard-wired framework spine (DomainResource -> Resource -> Base, DataType -> Element -> Base, …)
;;; and the primitive -> PrimitiveType link (the abstract types have no field schema to walk).
;;; System.* types are a flat lattice. A typeSpecifier may be namespaced (System.X / FHIR.x) or bare
;;; (resolved FHIR-first, then System).

(require racket/contract
         racket/string
         (only-in fhir/model/registry type-schema-of type-registered? all-types)
         (only-in (submod fhir/model/registry unchecked) type-registry-generation)
         (only-in fhir/model/schema type-schema-parent type-schema-spec-url)
         (only-in (submod "value.rkt" unchecked) item-fhir-type item-system-type system-value?)
         (only-in fhir/model/base primitive-type?)
         (only-in fhir/model/node fhir? fhir-type))

(provide
 (contract-out #:unprotected-submodule unchecked
  [item-is?       (-> any/c symbol? boolean?)]          ; item `is` typeSpecifier
  [item-of-type?  (-> any/c symbol? boolean?)]          ; item `as`/`ofType` (strict) typeSpecifier
  ;; item-is? and item-of-type? for one specifier, a node's answer remembered by its type (the
  ;; catalogue's variants, ir/variants.rkt; the closure back end's type filters)
  [item-is-tester      (-> symbol? (-> any/c boolean?))]
  [item-of-type-tester (-> symbol? (-> any/c boolean?))]
  [leaf-node-type      (-> symbol? (or/c symbol? #f))]
  [known-type?    (-> symbol? boolean?)]                ; is this typeSpecifier a real FHIR/System type?
  ;; the range is checked as a list only: the chain is remembered, and checking every symbol of it
  ;; on every call was a tenth of the static pass
  [fhir-ancestors (-> (or/c symbol? #f) list?)]
  [fhir-ancestors-strict (-> (or/c symbol? #f) list?)]   ; without the primitive-derivation edge (as/ofType)
  [primitive-codes (listof symbol?)]                    ; the FHIR primitive type names
  ;; registry-memo : (Symbol|#f -> X) -> (Symbol|#f -> X)   f remembered per key for as long as the
  ;; type registry is what it was (a logical model can be registered again under a name)
  [registry-memo  (-> (-> any/c any/c) (-> any/c any/c))]
  [type-info-of   (-> any/c (values symbol? symbol?))])) ; item -> (values namespace name) for type()
;; In-package callers require (submod "types.rkt" unchecked): the same names without their
;; contracts (the contracts are for callers outside the package).

(define framework-parents
  (hash 'DomainResource 'Resource
        'Resource 'Base
        'CanonicalResource 'DomainResource
        'MetadataResource 'CanonicalResource
        'Element 'Base
        'DataType 'Element
        'PrimitiveType 'DataType
        'BackboneElement 'Element
        'BackboneType 'DataType
        'Base #f))

(define primitive-codes
  '(base64Binary boolean canonical code date dateTime decimal id instant integer integer64
    markdown oid positiveInt string time unsignedInt uri url uuid xhtml))

;; FHIR primitive derivation (e.g. code is a specialization of string) — so `code is string` holds
(define prim-parent
  (hash 'code 'string 'id 'string 'markdown 'string
        'url 'uri 'canonical 'uri 'oid 'uri 'uuid 'uri
        'positiveInt 'integer 'unsignedInt 'integer 'instant 'dateTime))

;; registry-memo : (Symbol|#f -> X) -> (Symbol|#f -> X)
;; `f` remembered per key, for as long as the registry is what it was: a logical model can be
;; registered again under a name, and the registry's generation says when. What depends only on a
;; type (its ancestors, its elements, its choice members) is asked at every step of every path.
(define (registry-memo f)
  ;; (vector generation table last-key last-value): the answers of one generation in an immutable
  ;; table, and the last key asked with its answer (a path meets one type item after item). The
  ;; vector is replaced whole (two threads may share a memo); a mutable table's look-up took its
  ;; lock, about twenty nanoseconds at every step that asked.
  (define state (vector -1 (hasheq) none #f))
  (lambda (key)
    (define s state)
    (define now (type-registry-generation))
    (cond [(and (eq? (vector-ref s 2) key) (eqv? (vector-ref s 0) now)) (vector-ref s 3)]
          [else
           (define table (if (eqv? (vector-ref s 0) now) (vector-ref s 1) (hasheq)))
           (define known (hash-ref table key none))
           (define v (if (eq? known none) (f key) known))
           ;; f may have asked this memo itself: its answers are in the state as it is now
           (define s2 state)
           (define table2 (if (eqv? (vector-ref s2 0) now) (vector-ref s2 1) (hasheq)))
           (set! state (vector now (if (eq? known none) (hash-set table2 key v) table2) key v))
           v])))
(define none (string->uninterned-symbol "none"))

;; ancestor-chain : Symbol|#f Boolean -> (listof Symbol)   the type and its ancestors, up to Base.
;; With `derivation?` a primitive follows its FHIR derivation first (code -> string): `is` reads
;; the chain that way (code is string), `as`/`ofType` do not (the "contested" TCK ruling:
;; as(string) on a code is empty).
(define (ancestor-chain t derivation?)
  (let loop ([t t] [acc '()])
    (cond
      [(not t) (reverse acc)]
      [(and derivation? (hash-ref prim-parent t #f)) => (lambda (p) (loop p (cons t acc)))]
      [(memq t primitive-codes) (loop 'PrimitiveType (cons t acc))]
      [(type-schema-of t) => (lambda (sch) (loop (type-schema-parent sch) (cons t acc)))]
      [(hash-has-key? framework-parents t) (loop (hash-ref framework-parents t) (cons t acc))]
      [else (reverse (cons t acc))])))

;; fhir-ancestors : Symbol|#f -> (listof Symbol)   the FHIR ancestor chain of a type (self first)
(define fhir-ancestors (registry-memo (lambda (t) (ancestor-chain t #t))))
;; fhir-ancestors-strict : the chain without the primitive-derivation edge (for as/ofType)
(define fhir-ancestors-strict (registry-memo (lambda (t) (ancestor-chain t #f))))

(define (fhir-is?/anc item name anc)
  (define ft (item-fhir-type item))
  (and ft (and (memq name (anc ft)) #t)))
(define (fhir-is? item name) (fhir-is?/anc item name fhir-ancestors))

;; only a genuine System scalar (not a FHIR primitive/node) matches a System type
(define (system-is? item name)
  (and (system-value? item) (eq? (item-system-type item) name)))

(define system-type-names '(Boolean Integer Long Decimal String Date DateTime Time Quantity SimpleTypeInfo))

;; A TypeSpec is (cons Namespace Symbol): a type specifier as it is read —
;;   ('System . Integer)   System.Integer        ('FHIR . Patient)   FHIR.Patient
;;   (#f . Patient)        Patient: FHIR first, then System
;;   ('other . X)          a qualifier that is neither: no type
;; type-spec : Symbol -> TypeSpec   read once per symbol (the specifier was split at its dot for
;; every item an `ofType` looked at)
(define type-specs (make-weak-hasheq))
(define last-spec (cons #f #f))                     ; the last specifier asked with its TypeSpec
(define (type-spec typesym)
  (define l last-spec)
  (cond [(eq? (car l) typesym) (cdr l)]
        [else
         (define spec (or (hash-ref type-specs typesym #f)
                          (let ([spec (read-type-spec typesym)]) (hash-set! type-specs typesym spec) spec)))
         (set! last-spec (cons typesym spec))
         spec]))
(define (read-type-spec typesym)
  (define parts (string-split (symbol->string typesym) "."))
  (cond [(= (length parts) 2)
         (cons (cond [(string=? (car parts) "System") 'System] [(string=? (car parts) "FHIR") 'FHIR] [else 'other])
               (string->symbol (cadr parts)))]
        [else (cons #f typesym)]))

(define (fhir-type-name? nm) (or (type-registered? nm) (and (memq nm primitive-codes) #t)))
(define (system-type-name? nm) (and (memq nm system-type-names) #t))

;; known-type? : Symbol -> Boolean   does the type specifier name a FHIR or System type? Asked by
;; every `is`/`as`/`ofType`, so once per specifier while the registry is what it was
(define known-type? (registry-memo (lambda (typesym) (read-known-type? typesym))))
(define (read-known-type? typesym)
  (define spec (type-spec typesym))
  (case (car spec)
    [(System) (system-type-name? (cdr spec))]
    [(FHIR) (fhir-type-name? (cdr spec))]
    [(other) #f]
    [else (or (fhir-type-name? typesym) (system-type-name? typesym))]))

(define (item-is? item typesym) (item-matches? item typesym fhir-ancestors))
;; as()/ofType() use STRICT ancestry (no primitive-derivation edge)
(define (item-of-type? item typesym) (item-matches? item typesym fhir-ancestors-strict))

;; node-tester : (Item Symbol -> Boolean) -> (Symbol -> (Item -> Boolean))   the same test for one
;; specifier, its answer for a node remembered by the node's type: of a node (no System value, no
;; primitive struct) item-matches? asks only `item-fhir-type`, which is the node's type, and the
;; ancestry, which is the registry's. The table is the registry's as it is when the tester is made
;; (registry-memo): a tester is made for a call, or for a compiled program, which is made again
;; when the registry moves (ir/closure.rkt). Anything else is asked each time
;; parent-types : #f -> (hasheq Symbol #t)   every type that some other type is built on: a
;; registered type's parent, a framework type's, a primitive's (for the registry as it is)
(define parent-types
  (registry-memo
   (lambda (_)
     (define of-registered
       (for/fold ([h (hasheq 'PrimitiveType #t)]) ([t (in-list (all-types))])
         (define sch (type-schema-of t))
         (define p (and sch (type-schema-parent sch)))
         (if p (hash-set h p #t) h)))
     (for/fold ([h of-registered]) ([p (in-list (append (hash-values framework-parents) (hash-values prim-parent)))])
       (hash-set h p #t)))))
;; leaf-node-type : Symbol -> Symbol | #f   the type a specifier names when NO type is built on it
;; (most resource types): a node is of it exactly when the node's type is it — the ancestors of any
;; other type do not hold it, and a node is no System value. #f for a System specifier, a qualifier
;; that is neither, and a type something is built on.
(define (leaf-node-type typesym)
  (define spec (type-spec typesym))
  (and (memq (car spec) '(#f FHIR))
       (not (hash-ref (parent-types #f) (cdr spec) #f))
       (cdr spec)))

(define (node-tester match?)
  ;; per specifier, one table of node type -> answer shared by its testers (a box over an immutable
  ;; table, replaced whole); a tester keeps the last type it met with its answer in front of it
  (define by-specifier (registry-memo (lambda (_) (box (hasheq)))))
  (lambda (typesym)
    (define answers (by-specifier typesym))
    (define last (cons none #f))                  ; (type . answer), replaced whole
    (define leaf (leaf-node-type typesym))
    (lambda (item)
      (cond
        [(and leaf (fhir? item)) (eq? (fhir-type item) leaf)]
        [(fhir? item)
         (define ft (fhir-type item))
         (define l last)
         (cond [(eq? (car l) ft) (cdr l)]
               [else
                (define known (hash-ref (unbox answers) ft none))
                (define v (cond [(eq? known none)
                                 (define v (match? item typesym))
                                 (set-box! answers (hash-set (unbox answers) ft v))
                                 v]
                                [else known]))
                (set! last (cons ft v))
                v])]
        [else (match? item typesym)]))))
(define item-is-tester (node-tester (lambda (i t) (item-is? i t))))
(define item-of-type-tester (node-tester (lambda (i t) (item-of-type? i t))))

;; item-matches? : Item Symbol (Symbol -> (listof Symbol)) -> Boolean
(define (item-matches? item typesym anc)
  (define spec (type-spec typesym))
  (case (car spec)
    [(System) (system-is? item (cdr spec))]
    [(FHIR) (fhir-is?/anc item (cdr spec) anc)]
    [(other) #f]
    [else (or (fhir-is?/anc item typesym anc) (system-is? item typesym))]))

;; type() : (values namespace name). A FHIR-typed item reports FHIR + its type; a pure System
;; scalar reports System + its System type.
;; A nested element (Location.position, Patient.contact) has a type of this toolkit's making
;; (LocationPosition); in FHIR its type is the one it is built on (BackboneElement), and that is
;; the name type() answers — it answered the internal name.
(define (type-info-of item)
  (cond
    [(primitive-type? item) (values 'FHIR (item-fhir-type item))]
    [(fhir? item) (values 'FHIR (named-type (fhir-type item)))]
    [else (values 'System (or (item-system-type item) 'Any))]))

;; named-type : Symbol -> Symbol   the FHIR type a registered type is known by: itself, or for
;; the type of a nested element (its definition is an element of another's: `…#Location.position`)
;; the type it is built on
(define named-type
  (registry-memo
   (lambda (type)
     (define sch (type-schema-of type))
     (define url (and sch (type-schema-spec-url sch)))
     (if (and (string? url) (regexp-match? #rx"#[^.#]+[.]" url) (type-schema-parent sch))
         (named-type (type-schema-parent sch))
         type))))

(module+ test
  (require rackunit
           (only-in fhir/model/node fhir)
           (only-in fhir/r5/schemas))     ; register R5 types for ancestry
  ;; a nested element's type is known by the type it is built on
  (check-eq? (named-type 'PatientContact) 'BackboneElement)
  (check-eq? (named-type 'Patient) 'Patient)
  (check-eq? (named-type 'HumanName) 'HumanName)
  (let-values ([(ns nm) (type-info-of (fhir 'PatientContact (hasheq)))]) (check-eq? nm 'BackboneElement))
  ;; FHIR ancestry via the registry
  (check-true  (and (memq 'DomainResource (fhir-ancestors 'Patient)) #t))
  (check-true  (and (memq 'Resource (fhir-ancestors 'Patient)) #t))
  (check-true  (and (memq 'Element (fhir-ancestors 'HumanName)) #t))
  (check-true  (and (memq 'Quantity (fhir-ancestors 'Age)) #t))       ; constraint type
  (check-equal? (fhir-ancestors 'date) '(date PrimitiveType DataType Element Base))
  ;; is on nodes + system scalars
  (check-true  (item-is? (fhir 'Patient (hasheq)) 'Patient))
  (check-true  (item-is? (fhir 'Patient (hasheq)) 'DomainResource))
  (check-true  (item-is? (fhir 'Patient (hasheq)) 'FHIR.Resource))
  (check-false (item-is? (fhir 'Patient (hasheq)) 'HumanName))
  (check-true  (item-is? 5 'Integer))
  (check-true  (item-is? 5 'System.Integer))
  (check-false (item-is? 5 'Decimal))
  (check-true  (item-is? "x" 'String))
  ;; a specifier is read once: qualified, unqualified, and a qualifier that names no model
  (check-equal? (type-spec 'System.Integer) '(System . Integer))
  (check-equal? (type-spec 'Patient) '(#f . Patient))
  (check-equal? (type-spec 'Foo.Patient) '(other . Patient))
  (check-true  (known-type? 'FHIR.Patient))
  (check-true  (known-type? 'code))
  (check-false (known-type? 'System.Patient))
  (check-false (known-type? 'Foo.Patient))
  (check-false (item-is? (fhir 'Patient (hasheq)) 'Foo.Patient))
  ;; `is` follows a primitive's derivation, `as`/`ofType` do not
  (check-equal? (fhir-ancestors 'code) '(code string PrimitiveType DataType Element Base))
  (check-equal? (fhir-ancestors-strict 'code) '(code PrimitiveType DataType Element Base))
  (check-equal? (fhir-ancestors #f) '())
  ;; registry-memo asks once per key (a #f answer is remembered too)
  (let* ([asked 0] [f (registry-memo (lambda (k) (set! asked (add1 asked)) (and k (list k))))])
    (check-equal? (list (f 'a) (f 'a) (f #f) (f #f)) '((a) (a) #f #f))
    (check-equal? asked 2)))
