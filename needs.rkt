#lang racket/base

;;; needs.rkt — what an expression needs of a resource before it can select anything.
;;;
;;; A store asks every search parameter of a type of every resource it indexes, and most of them
;;; select nothing: `Patient.deceased` of a living patient, `Observation.component.code` of an
;;; observation with no components. Over US Core's examples two evaluations in three are of that
;;; kind, and each costs what an evaluation costs. Whether such an expression can select anything
;;; is decided by the first element its path takes of the resource — and that is a question of the
;;; resource's JSON keys, answered without evaluating.
;;;
;;; This is strictness analysis: a path step, and the functions listed below, answer nothing when
;;; given nothing, so an expression built only of them is STRICT in the element it starts from.
;;;
;;; A Need is one of:
;;;  - #f                 nothing is said: evaluate the expression
;;;  - (listof Symbol)    keys of the resource's JSON object. A resource of the type whose JSON
;;;                       holds NONE of them is one in which the expression answers no item (and
;;;                       raises nothing). For an element: its key and the key of its primitive
;;;                       extensions (`birthDate`, `_birthDate`); for a choice element also each
;;;                       member's (`deceasedBoolean`, `_deceasedBoolean`, `deceasedDateTime` …).
;;;                       An empty list: the expression never selects anything in such a type.
;;;
;;; The law is held over published material by tests/evaluator-harness.rkt (`check-needs`): every
;;; search parameter branch over every example whose JSON holds none of its Need's keys answers
;;; nothing when evaluated.

(require racket/contract
         racket/match
         (only-in "parser/ast.rkt" fp-invoke fp-call fp-index fp-binop fp-typeop fp-lit)
         (only-in (submod "navigate.rkt" unchecked) absent-plan defined-names)
         (only-in racket/list append-map)
         (only-in fhir/model/registry type-registered?)
         (only-in (submod "types.rkt" unchecked) known-type? fhir-ancestors-strict primitive-codes))

(provide
 (contract-out
  [fhirpath-needs (-> any/c (or/c symbol? #f) (or/c #f (listof symbol?)))])  ; ast type -> Need
 ;; need-met? : Need JSON-object -> Boolean. Provided without a contract: it is asked for every
 ;; parameter of every resource a store indexes, and a contract's wrapper cost a third of what
 ;; the question saves (0.2 µs a call, measured in tests/bench.rkt).
 need-met?)

;; fhirpath-needs : ast Symbol|#f -> Need   the Need of an expression evaluated on ONE resource of
;; the type (the resource is the input, as a store or a view gives it)
;; FHIRPATH_EXPERIMENT_OFF=NEEDS says nothing of any expression, so the two arms of a consumer can
;; be timed in one build (EXPERIMENTS.md).
(define off? (let ([v (getenv "FHIRPATH_EXPERIMENT_OFF")]) (and v (member "NEEDS" (regexp-split #rx"," v)) #t)))
(define (fhirpath-needs ast type)
  (and type (not off?) (keys (reach ast type))))

;; need-met? : Need JSON-object -> Boolean   may the expression select something in the resource
;; whose JSON object this is? (#t when nothing is said)
(define (need-met? need json)
  (or (not need)
      (let loop ([ks need])
        (and (pair? ks) (or (hash-has-key? json (car ks)) (loop (cdr ks)))))))

;; A Reach is what an expression's value rests on, one of:
;;  - #f                 not known
;;  - 'resource          it is the resource itself
;;  - (listof Symbol)    it is empty unless the resource's JSON holds one of these keys
;;  - (choice base ms)   the same, for a choice element of the resource taken just now: empty
;;                       unless the JSON holds a key of one of its members `ms` — which a type
;;                       test straight after it narrows (`value.ofType(Quantity)`)
(struct choice (base members))

;; keys : Reach -> (listof Symbol)|#f   a Reach that names keys, as its keys
(define (keys r)
  (cond [(list? r) r]
        [(choice? r) (append (keys-of (choice-base r)) (append-map keys-of (choice-members r)))]
        [else #f]))

;; reach : ast Symbol -> Reach
(define (reach ast type)
  (match ast
    [(fp-invoke #f name) (step 'resource name type)]
    [(fp-invoke target name) (step (reach target type) name type)]
    [(fp-call (? values target) (or 'ofType 'as) (list t))
     (of-type (reach target type) (type-name t) type)]
    [(fp-call (? values target) name args)
     (define r (reach target type))
     (cond [(and (keys r) (strict-call? name args)) (keys r)]
           ;; extension('url') of the resource reads its `extension` element
           [(and (eq? r 'resource) (eq? name 'extension) (strict-call? name args)) (keys-of 'extension)]
           [else #f])]
    [(fp-typeop 'as operand t) (of-type (reach operand type) t type)]
    [(fp-index target (fp-lit (? exact-integer?))) (keys (reach target type))]
    [(fp-binop 'union l r)
     (define a (keys (reach l type)))
     (define b (keys (reach r type)))
     (and a b (append a b))]
    [_ #f]))

;; step : Reach Symbol Symbol -> Reach   a path step `name` taken of a value with this Reach
(define (step r name type)
  (cond
    [(not r) #f]
    [(keys r)]                                       ; a step of nothing is nothing
    [else                                            ; a step of the resource: as navigate.rkt reads it
     (define plan (absent-plan type name))
     (cond
       ;; the type's own name (or an ancestor's) is the resource — unless the type has an element
       ;; of that name, which a resource holding it would answer instead
       [(eq? plan 'self) (and (not (memq name (defined-names type))) 'resource)]
       [(eq? plan 'foreign) #f]                      ; another resource type's name: an error
       [(null? plan) (keys-of name)]
       [else (choice name plan)])]))

;; of-type : Reach Symbol|#f Symbol -> Reach   `ofType(t)` / `as t` of a value with this Reach:
;; strict, when the type is one; of a choice element just taken, only the members whose values
;; can be of the type (decided for a FHIR type's name: the member `valueQuantity` holds a
;; Quantity, and a value is of a type when the type is among its own type's ancestors)
(define (of-type r t type)
  (cond
    [(not (and t (known-type? t) (keys r))) #f]
    [(and (choice? r) (fhir-type-of t))
     => (lambda (asked)
          (define base (choice-base r))
          (define kept (filter (lambda (m) (member-may-be? base m asked)) (choice-members r)))
          ;; the choice's own name is a key only where the type has an element of that name
          (append (if (memq base (defined-names type)) (keys-of base) '()) (append-map keys-of kept)))]
    [else (keys r)]))

;; fhir-type-of : Symbol -> Symbol|#f   the FHIR type a specifier names (`Quantity`,
;; `FHIR.Quantity`), #f for a System type or a name that is none
(define (fhir-type-of t)
  (define text (symbol->string t))
  (define name (cond [(regexp-match #rx"^FHIR[.](.+)$" text) => (lambda (m) (string->symbol (cadr m)))]
                     [(regexp-match? #rx"[.]" text) #f]
                     [else t]))
  (and name (fhir-type? name) name))

(define (fhir-type? name) (or (type-registered? name) (and (memq name primitive-codes) #t)))

;; member-may-be? : Symbol Symbol Symbol -> Boolean   may a value under the member's key be of the
;; FHIR type asked for? The member is named for its type (`value` + `Quantity`, `value` +
;; `DateTime` for dateTime); a member whose type cannot be told is kept.
(define (member-may-be? base member asked)
  (define suffix (substring (symbol->string member) (string-length (symbol->string base))))
  (define candidates
    (if (string=? suffix "")
        '()
        (filter fhir-type?
                (list (string->symbol suffix)
                      (string->symbol (string-append (string (char-downcase (string-ref suffix 0))) (substring suffix 1)))))))
  (or (null? candidates)
      (for/or ([c (in-list candidates)]) (and (memq asked (fhir-ancestors-strict c)) #t))))

;; keys-of : Symbol -> (listof Symbol)   the JSON keys an element's values are written under
(define (keys-of name)
  (list name (string->symbol (string-append "_" (symbol->string name)))))

;; strict-call? : Symbol (listof ast) -> Boolean   is this call one that answers nothing, and
;; raises nothing, when its input is nothing? The functions are listed with the arguments they
;; take: a call written otherwise raises whatever its input.
(define (strict-call? name args)
  (match* (name args)
    [((or 'first 'last 'tail 'single 'distinct 'resolve 'children 'descendants) (list)) #t]
    [((or 'where 'select 'repeat) (list _)) #t]      ; the argument is evaluated per item: of none, never
    [('extension (list (fp-lit (? string?)))) #t]
    [((or 'skip 'take) (list (fp-lit (? exact-integer?)))) #t]
    [(_ _) #f]))

;; type-name : ast -> Symbol|#f   a type specifier as written (`Quantity`, `System.Decimal`)
(define (type-name a)
  (match a
    [(fp-invoke #f name) name]
    [(fp-invoke target name)
     (define t (type-name target))
     (and t (string->symbol (string-append (symbol->string t) "." (symbol->string name))))]
    [_ #f]))

(module+ test
  (require rackunit (only-in fhir/r5/schemas)
           (only-in "parser/parse.rkt" parse-fhirpath))
  (define (needs text type) (fhirpath-needs (parse-fhirpath text) type))
  ;; an element of the resource: its key and its primitive extensions' key
  (check-equal? (needs "Patient.birthDate" 'Patient) '(birthDate _birthDate))
  (check-equal? (needs "birthDate" 'Patient) '(birthDate _birthDate))
  (check-equal? (needs "Patient.name.given" 'Patient) '(name _name))
  ;; an ancestor's name is the resource too
  (check-equal? (needs "Resource.meta.lastUpdated" 'Patient) '(meta _meta))
  (check-equal? (needs "DomainResource.text" 'Patient) '(text _text))
  ;; a choice element: every member's keys
  (let ([ks (needs "Patient.deceased" 'Patient)])
    (for ([k '(deceased deceasedBoolean _deceasedBoolean deceasedDateTime _deceasedDateTime)])
      (check-not-false (memq k ks) (format "~a" k))))
  ;; a type test straight after a choice element keeps the members that can be of the type
  (check-equal? (needs "Observation.value.ofType(Quantity)" 'Observation) '(valueQuantity _valueQuantity))
  (check-equal? (needs "(Observation.value as dateTime)" 'Observation) '(valueDateTime _valueDateTime))
  (check-equal? (needs "Observation.value.as(FHIR.string)" 'Observation) '(valueString _valueString))
  (check-equal? (needs "Condition.onset.ofType(Quantity)" 'Condition) '(onsetAge _onsetAge))   ; an Age is a Quantity
  (check-equal? (needs "Condition.onset.ofType(Age).value" 'Condition) '(onsetAge _onsetAge))
  (check-equal? (needs "Patient.deceased.ofType(Coding)" 'Patient) '())                        ; no member can be
  (check-not-false (memq 'valueString (needs "Observation.value.ofType(System.String)" 'Observation)))  ; not narrowed
  (check-not-false (memq 'valueQuantity (needs "Observation.value.where(true).ofType(string)" 'Observation)))
  ;; strict functions and operators keep the Need
  (check-equal? (needs "Patient.name.where(use = 'official').given.first()" 'Patient) '(name _name))
  (check-equal? (needs "Patient.extension('http://x').value.ofType(Coding)" 'Patient) '(extension _extension))
  (check-equal? (needs "(Patient.birthDate as date)" 'Patient) '(birthDate _birthDate))
  (check-equal? (needs "Patient.name[0].family" 'Patient) '(name _name))
  (check-equal? (needs "Patient.link.other.resolve()" 'Patient) '(link _link))
  (check-equal? (needs "(Patient.name | Patient.telecom).first()" 'Patient) '(name _name telecom _telecom))
  ;; what answers something of nothing, or may raise, has no Need
  (check-false (needs "Patient.deceased.exists()" 'Patient))
  (check-false (needs "Patient.name.count()" 'Patient))
  (check-false (needs "Patient.name.empty()" 'Patient))
  (check-false (needs "Patient.name.given & 'x'" 'Patient))
  (check-false (needs "Patient" 'Patient))                         ; the resource itself
  (check-false (needs "Patient.where(active)" 'Patient))
  (check-false (needs "Observation.code" 'Patient))                ; another type's name: an error
  (check-false (needs "Patient.name.ofType(NoSuchType)" 'Patient)) ; raises whatever the input
  (check-false (needs "Patient.name.first(1)" 'Patient))
  (check-false (needs "Patient.name.skip(1 + 1)" 'Patient))
  (check-false (needs "Patient.name" #f))
  ;; a name the type has nothing for selects nothing, whatever the resource holds beside it
  (check-equal? (needs "Patient.nonesuch" 'Patient) '(nonesuch _nonesuch))
  ;; need-met?
  (check-true (need-met? #f (hasheq)))
  (check-true (need-met? '(name _name) (hasheq 'name '())))
  (check-true (need-met? '(birthDate _birthDate) (hasheq '_birthDate (hasheq))))
  (check-false (need-met? '(name _name) (hasheq 'id "a")))
  (check-false (need-met? '() (hasheq 'id "a"))))

;; for the IR's catalogue (ir/catalogue.rkt): its traits must agree with what this pass relies on
(module+ for-ir (provide strict-call?))
