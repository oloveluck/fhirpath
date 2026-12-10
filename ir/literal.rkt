#lang racket/base

;;; ir/literal.rkt — an IR Literal as the AST literal runtime.rkt's `lit->coll` reads.
;;;
;;; The IR keeps a literal's lexeme (fhir/ir/ast: lit-decimal, lit-quantity, the temporals as
;;; text); its value is read by the one definition the evaluators share (runtime.rkt `lit->coll`,
;;; which reads a lexeme once per literal, by identity). So the AST literal made for an IR literal
;;; is made once per IR literal (by identity: a lowered program is shared) and handed back after.

(require racket/match fhir/ir/ast "../parser/ast.rkt")

(provide fhirpath-literal)

;; made : (weak hasheq IR-literal-struct -> AST literal)
(define made (make-weak-hasheq))

;; fhirpath-literal : Literal -> AST literal
(define (fhirpath-literal v)
  (cond [(or (exact-integer? v) (string? v) (boolean? v) (symbol? v)) v]
        [(hash-ref made v #f) => values]
        [else (define a (convert v)) (hash-set! made v a) a]))

;; convert : Literal -> AST literal
(define (convert v)
  (match v
    [(lit-decimal lexeme) (dec-lit lexeme)]
    [(lit-long digits) (long-lit digits)]
    [(lit-quantity n unit) (qty-lit (if (lit-decimal? n) (dec-lit (lit-decimal-lexeme n)) n) unit)]
    [(lit-date t) (date-lit t)]
    [(lit-datetime t) (datetime-lit t)]
    [(lit-time t) (time-lit t)]
    [_ v]))

(module+ test
  (require rackunit)
  (define l (lit-quantity (lit-decimal "1.50") "mg"))
  (check-equal? (fhirpath-literal l) (qty-lit (dec-lit "1.50") "mg"))
  (check-eq? (fhirpath-literal l) (fhirpath-literal l) "made once")
  (check-equal? (fhirpath-literal 3) 3)
  (check-equal? (fhirpath-literal (lit-date "2024-01")) (date-lit "2024-01")))
