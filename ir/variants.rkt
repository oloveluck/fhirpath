#lang racket/base

;;; ir/variants.rkt — an operation replaced by a variant of it the catalogue holds (core -> core).
;;; A variant (ir/catalogue.rkt, "variants") is its base under another id: the same operands, answers,
;;; errors and traits (its entry is the base's, and tests/traits-test.rkt holds it as it holds every
;;; entry); only how it computes differs. The pass puts one where the program says it pays:
;;;   x.ofType(T)  (call fp.ofType x T)  ->  fp.ofType/fast   T a literal naming a complex FHIR type
;;;   x is T       (call fp.op.is x T)   ->  fp.op.is/fast    (a resource, a datatype or a backbone
;;;   x as T       (call fp.op.as x T)   ->  fp.op.as/fast     element: what is tested is a node's type)
;;; The fast ones remember a node's answer by the node's type (types.rkt `node-decider`): the base asks
;;; the specifier's reading and the type's ancestry for every item, about 25 ns, where most items of a
;;; loop are of a few types (measured: EXPERIMENTS.md, "the ceiling's passes"). A System value or a
;;; primitive is asked as the base asks it, so the variant is exact for every specifier; the pass
;;; chooses it only where T says the items tested are nodes.

(require racket/match
         fhir/ir/ast
         (only-in (submod fhir/ir/passes unchecked) map-children)
         (only-in (submod fhir/ir/address unchecked) address-program)
         (only-in "typetest.rkt" complex-name))

(provide variants-program variant-of)

;; variant-of : OpId -> OpId | #f   the variant the pass puts for a base
(define (variant-of op)
  (case op [(fp.ofType) 'fp.ofType/fast] [(fp.op.is) 'fp.op.is/fast] [(fp.op.as) 'fp.op.as/fast] [else #f]))

;; variants-program : Program Symbol|#f -> Program
(define (variants-program p root)
  (match p
    [(expr-program ps t x) (address-program (expr-program ps t (vary x)))]))

;; vary : Expr -> Expr   bottom-up, every base with a complex FHIR specifier made its variant
(define (vary x)
  (define y (map-children x (lambda (c _role) (vary c))))
  (match y
    [(ir-call (app variant-of (? symbol? v)) (list s (and lt (ir-lit (? complex-name) _ _))) l) (ir-call v (list s lt) l)]
    [_ y]))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in fhir/ir/print ir->sexp)
           (only-in "../parser/parse.rkt" parse-fhirpath) (only-in "lower.rkt" lower-program))
  (define (varied text [type 'Bundle])
    (match (ir->sexp (variants-program (lower-program (parse-fhirpath text) type) type)) [(list 'expr-program _ _ e) e]))
  (check-match (varied "entry.resource.ofType(Encounter)") `(call fp.ofType/fast . ,_))
  (check-match (varied "entry.resource is Encounter") `(call fp.op.is/fast . ,_))
  (check-match (varied "entry.resource as FHIR.Encounter") `(call fp.op.as/fast . ,_))
  ;; a primitive, a System type, no type: left to the base
  (check-match (varied "entry.fullUrl.ofType(uri)") `(call fp.ofType . ,_))
  (check-match (varied "entry.fullUrl.ofType(System.String)") `(call fp.ofType . ,_))
  (check-match (varied "entry.ofType(Nonsense)") `(call fp.ofType . ,_)))
