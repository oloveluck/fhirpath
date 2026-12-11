#lang racket/base

;;; ir/typetest.rkt — type tests decided by the types the program knows (core -> core): dead branches
;;; of the plan's phase 2, by the guarantee tests/evaluator-harness.rkt's `check-step-types` holds
;;; (every item reaching a node ir/types types as S is a node of S or of a type built on S).
;;;
;;; S is the subject's type (ir/types), a COMPLEX type (a resource, a datatype or a backbone element,
;;; not a primitive: its items are nodes, never System values). T is the specifier, a literal naming a
;;; registered FHIR type (unqualified or `FHIR.`). The ancestry is types.rkt's, the one the tests run
;;; on (`fhir-ancestors-strict` for ofType/as, `fhir-ancestors` for is).
;;;   T HOLDS of every item     T is S or one of S's ancestors
;;;   T holds of NO item        neither is an ancestor of the other (a type built on S is between
;;;                             S and nothing T is: the ancestry is a tree)
;;; and the rules:
;;;   a step naming a resource type that is S or an ancestor of it (`Patient.name`'s head over a
;;;   Patient) is the focus itself (navigate.rkt's 'self plan)       (nav s Name)  ->  s
;;;   x.ofType(T), x as T   holds: x;  holds of none: {} when x is pure and reads nothing (a variable:
;;;                         a navigation it would skip reads a node's fields, which the node records —
;;;                         ir/fold.rkt, READS)
;;;   x.as(T)               the same, when x holds at most one item (as() of several raises)
;;;   x.is(T), x is T       true or false, when x holds exactly one item and is pure (of none
;;;                         it is empty, of several it raises)
;;; A specifier that names no type, a primitive or a System type is left to run.

(require racket/match
         fhir/ir/ast (submod fhir/ir/effects unchecked)
         (only-in (submod fhir/ir/address unchecked) address-program)
         (only-in fhir/model/registry type-registered?)
         (only-in (submod "../types.rkt" unchecked) fhir-ancestors fhir-ancestors-strict primitive-codes)
         (only-in racket/string string-split)
         "effects.rkt" "rewrite.rkt"
         (only-in "types.rkt" expr-type)
         (only-in "lower.rkt" literal-type)
         (only-in "fold.rkt" reads-nothing?))

(provide typetest-program verdict (rename-out [fhir-name complex-name]))

;; complex? : Symbol -> Boolean   a registered type whose items are nodes (no primitive)
(define (complex? S)
  (and (type-registered? S) (not (memq S primitive-codes)) (not (memq 'PrimitiveType (fhir-ancestors S)))))

;; fhir-name : Literal -> Symbol | #f   the FHIR type a specifier names (unqualified or FHIR.)
(define (fhir-name t)
  (and (symbol? t)
       (match (string-split (symbol->string t) "." #:trim? #f)
         [(list n) (let ([n (string->symbol n)]) (and (complex? n) n))]
         [(list "FHIR" n) (let ([n (string->symbol n)]) (and (complex? n) n))]
         [_ #f])))

;; verdict : Symbol Literal (Symbol -> (listof Symbol)) -> 'holds | 'none | #f
(define (verdict S t anc)
  (define T (fhir-name t))
  (cond [(not (and S T (complex? S))) #f]
        [(memq T (anc S)) 'holds]
        [(memq S (anc T)) #f]
        [else 'none]))

;; typetest-program : Program Symbol|#f -> Program
(define (typetest-program p root)
  (define of (fhirpath-effects root))
  (define (decide x pl)
    (define w (place-where pl))
    (define cx (place-cx pl))
    (define (S-of s) (expr-type s w))
    (define (pure? s) (and (pure-fx? (of s cx)) (reads-nothing? s)))
    (define (card s) (fx-card (of s cx)))
    (define (empty-lit l) (ir-lit 'empty 'Any l))
    (match x
      ;; a head naming the focus's own resource type, or an ancestor resource type
      [(ir-nav s (step-dyn n) _)
       #:when (let ([S (S-of s)]) (and S (complex? S) (memq n (fhir-ancestors S)) (memq 'Resource (fhir-ancestors n))))
       s]
      [(ir-call (and op (or 'fp.ofType 'fp.op.as)) (list s (ir-lit t _ _)) l)
       (case (verdict (S-of s) t fhir-ancestors-strict)
         [(holds) s]
         [(none) (if (pure? s) (empty-lit l) x)]
         [else x])]
      [(ir-call 'fp.as (list s (ir-lit t _ _)) l)
       #:when (at-most-one? (card s))
       (case (verdict (S-of s) t fhir-ancestors-strict)
         [(holds) s]
         [(none) (if (pure? s) (empty-lit l) x)]
         [else x])]
      [(ir-call (or 'fp.is 'fp.op.is) (list s (ir-lit t _ _)) l)
       #:when (and (eq? (card s) 'one) (pure? s))
       (case (verdict (S-of s) t fhir-ancestors)
         [(holds) (ir-lit #t (literal-type #t) l)]
         [(none) (ir-lit #f (literal-type #f) l)]
         [else x])]
      [_ x]))
  (match p
    [(expr-program ps t x) (address-program (expr-program ps t (rewrite x (root-place root) decide)))]))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in fhir/ir/print ir->sexp)
           (only-in "../parser/parse.rkt" parse-fhirpath) (only-in "lower.rkt" lower-program))
  (define (decided text [type 'Patient])
    (match (ir->sexp (typetest-program (lower-program (parse-fhirpath text) type) type)) [(list 'expr-program _ _ e) e]))
  ;; the head of a path naming the focus's type
  (check-equal? (decided "Patient.name") '(nav (var $focus 0 0) (field name many Patient)))
  (check-equal? (decided "DomainResource.text") (decided "text"))
  (check-match (decided "Observation.code") `(nav (nav . ,_) . ,_))       ; another type: it raises, as before
  ;; ofType: holds of every item, or of none
  (check-equal? (decided "name.ofType(HumanName)") '(nav (var $focus 0 0) (field name many Patient)))
  (check-equal? (decided "name.ofType(Element)") '(nav (var $focus 0 0) (field name many Patient)))
  (check-match (decided "name.ofType(Quantity)") `(call fp.ofType (nav . ,_) . ,_))   ; the step reads the resource
  (check-equal? (decided "ofType(Observation)") '(lit 'empty))
  (check-match (decided "name.ofType(string)") `(call fp.ofType . ,_))     ; a primitive: left to run
  (check-match (decided "name.ofType(Nonsense)") `(call fp.ofType . ,_))
  ;; is: of exactly one item
  (check-equal? (decided "name.where($this is HumanName)") (decided "name.where(true)"))
  (check-match (decided "name is HumanName") `(call fp.op.is . ,_))        ; several items may raise
  (check-match (decided "{}.ofType(Coding) is Coding") `(call fp.op.is . ,_)) ; of none it is empty, not true
  ;; a head naming a datatype ancestor is a field of that name (none), not the focus
  (check-match (decided "name.Element") `(nav (nav . ,_) (dyn Element)))
  ;; a multi-base union's foreign branch over a Patient selects nothing
  (check-match (decided "Patient.name | Practitioner.name")
               `(call fp.op.union (let () (nav (var $focus 1 0) (field name many Patient))) (let () (nav (lit 'empty) . ,_))))
  (check-equal? (verdict 'Patient 'Resource fhir-ancestors) 'holds)
  (check-equal? (verdict 'Resource 'Patient fhir-ancestors) #f)
  (check-equal? (verdict 'Patient 'Observation fhir-ancestors) 'none)
  (check-false (verdict 'Patient 'System.String fhir-ancestors)))
