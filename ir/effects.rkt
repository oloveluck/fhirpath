#lang racket/base

;;; ir/effects.rkt — what FHIRPath tells (submod fhir/ir/effects unchecked) (the effect inference per expression) that the
;;; IR alone cannot: the Facts.
;;;   truth      fp.is-true
;;;   var-card   $focus and $this hold one item in a loop's body (each, aggregate, a sort key); at the
;;;              root, one when the program was lowered for a type (ir.rkt's `lowered` is asked for a
;;;              type only for an input that is one resource of it: eval.rkt's entries, the harness),
;;;              else any number; in an operand a lazy function evaluates, any number; $index one;
;;;              $total any
;;;   literal-fx a literal is evaluated as the back ends evaluate it (runtime.rkt `lit->coll`): one that
;;;              raises (@2019-02-29) raises, `{}` holds none, a time that is no time holds none
;;;   step-raises? a step raises only where it names a resource type (navigate.rkt: "X is not the
;;;              context"); children() and descendants() raise nothing
;;;   settled?   the cause "an operand of several items where one is expected" is settled when every
;;;              operand at a 'one or 'opt position holds at most one item (tests/traits-test.rkt holds
;;;              every entry to exactly that); "a type specifier that names no type" when the
;;;              specifier is a literal naming a known type (types.rkt `known-type?`). No other cause
;;;              is ever settled: the kinds of values are not inferred
;;;   lazy-ctx   and/or, and ir/hoist.rkt's fp.cells and fp.once, evaluate their operands where they
;;;              stand; a lazy function its subject where it stands and its arguments where it
;;;              chooses ('unknown)
;;; `fhirpath-effects` is the inference with these facts ((submod fhir/ir/effects unchecked) `make-effects`).

(require racket/match
         fhir/ir/ast fhir/ir/catalogue (submod fhir/ir/effects unchecked)
         (only-in (submod "../navigate.rkt" unchecked) resource-type-name?)
         (only-in (submod "../types.rkt" unchecked) known-type?)
         (only-in "../runtime.rkt" lit->coll)
         "literal.rkt" (only-in "catalogue.rkt" causes truth-op))

(provide fhirpath-facts fhirpath-effects fhirpath-program-effects lazy-ctx)

;; literal-fx : Literal -> Fx
(define (literal-fx v)
  (define coll (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll (fhirpath-literal v))))
  (cond [(not coll) (fx '() #t 'many)]
        [(null? coll) (fx '() #f 'none)]
        [(null? (cdr coll)) (fx '() #f 'one)]
        [else (fx '() #f 'many)]))

;; var-card : Boolean -> (Symbol Where -> Card)   for a program over one typed resource, or not
(define ((var-card typed?) name where)
  (case name
    [($focus $this) (if (or (eq? where 'item) (and typed? (eq? where 'root))) 'one 'many)]
    [($index) 'one]
    [else 'many]))

;; step-raises? : Step -> Boolean
(define (step-raises? s)
  (match s
    [(or (step-dyn n) (step-field n _ _) (step-choice n _ _)) (resource-type-name? n)]
    [_ #f]))

;; type-operand : OpId -> Natural | #f   where a type test's specifier stands
(define (type-operand op) (and (memq op '(fp.ofType fp.is fp.as fp.op.is fp.op.as fp.ofType/fast fp.op.is/fast fp.op.as/fast)) 1))

;; settled? : String OpEntry (listof Expr) (listof Fx) -> Boolean
(define several (hash-ref causes 'several))
(define no-type (hash-ref causes 'type))
(define (settled? cause e operands parts)
  (cond
    [(equal? cause several) (within-cardinality? e parts)]
    [(equal? cause no-type)
     (define i (type-operand (op-entry-id e)))
     (and i (< i (length operands))
          (match (list-ref operands i)
            [(ir-lit (? symbol? t) _ _) (known-type? t)]
            [_ #f]))]
    [else #f]))

;; lazy-ctx : OpId Natural Where -> Where
(define (lazy-ctx op i where)
  (if (or (memq op '(fp.op.and fp.op.or fp.cells fp.once)) (zero? i)) where 'unknown))

;; fhirpath-facts : Symbol|#f -> Facts   for a program lowered for this root type (#f: none)
(define typed-facts (facts truth-op (var-card #t) literal-fx step-raises? settled? lazy-ctx))
(define untyped-facts (facts truth-op (var-card #f) literal-fx step-raises? settled? lazy-ctx))
(define (fhirpath-facts root-type) (if root-type typed-facts untyped-facts))

;; fhirpath-effects : Symbol|#f -> (Expr Ctx -> Fx)   a fresh inference (it remembers what it was asked)
(define (fhirpath-effects root-type) (make-effects (fhirpath-facts root-type)))
;; fhirpath-program-effects : Program Symbol|#f -> (Expr -> Fx | #f)
(define (fhirpath-program-effects p root-type) (program-effects (fhirpath-facts root-type) p))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in "../parser/parse.rkt" parse-fhirpath)
           (only-in "lower.rkt" lower-program))
  (define (root-fx text [type 'Patient])
    (define p (lower-program (parse-fhirpath text) type))
    ((fhirpath-program-effects p type) (expr-program-expr p)))
  ;; a where body over single-valued elements compared with literals: pure, so a loop may stop early
  (define p (lower-program (parse-fhirpath "name.where(use = 'official' and family = 'x')") 'Patient))
  (define body (match (expr-program-expr p) [(ir-each _ _ _ b _) b]))
  (check-true (pure-fx? ((fhirpath-program-effects p 'Patient) body)))
  ;; over a repeating element it may raise (`given = 'x'` is fine, `given.single()` is not)
  (define q (lower-program (parse-fhirpath "name.where(given.single() = 'x')") 'Patient))
  (check-true (fx-raises? ((fhirpath-program-effects q 'Patient) (match (expr-program-expr q) [(ir-each _ _ _ b _) b]))))
  ;; at the root the focus is the input: one typed resource, else any number (and of several raises)
  (check-false (fx-raises? (root-fx "active and true")))
  (check-true (fx-raises? (root-fx "active and true" #f)))
  (check-false (fx-raises? (root-fx "1 = 2")))
  (check-true (fx-raises? (root-fx "@2019-02-29")))
  (check-equal? (fx-card (root-fx "{}")) 'none)
  (check-equal? (fx-kinds (root-fx "now()")) '(clock))
  (check-equal? (fx-kinds (root-fx "defineVariable('v', 1)")) '(binds))
  ;; a type test with a known specifier settles its type cause; an unknown one does not
  (check-false (fx-raises? (root-fx "name.ofType(HumanName)")))
  (check-true (fx-raises? (root-fx "name.ofType(Nonsense)")))
  ;; a step naming another resource type raises; one naming an element does not
  (check-true (fx-raises? (root-fx "Observation.code")))
  (check-false (fx-raises? (root-fx "name.given"))))
