#lang racket/base

;;; ir-text-test.rkt — the IR's text (fhir/ir/print's complete mode, fhir/ir/read) is lossless on every
;;; program FHIRPath's lowering and passes make. THE LAW, for each program p and its text t = (ir->text p):
;;;   (text->ir t) is p (equal?: every field, slots, types on steps, literal lexemes, positions), and
;;;   (ir->text (text->ir t)) is t (the canonical text is a fixpoint).
;;; Over tests/corpus.rkt's distinct ASTs (as lower-test.rkt reads them), each lowered with no type and
;;; with three (as lower-test.rkt lowers them), and each of those through every pass (ir/optimize: the
;;; programs a back end is given). A program with what the grammar has no form for would be written
;;; with the escape (#:datum …): none of FHIRPath's is, which the test counts.

(require rackunit racket/list racket/match racket/string
         (only-in fhir/r5/schemas)
         fhir/ir/ast
         (only-in fhir/ir/print ir->text)
         (only-in fhir/ir/read text->ir)
         (only-in "../parser/parse.rkt" parse-fhirpath)
         (only-in "../ir/lower.rkt" lower-program)
         (only-in "../ir/optimize.rkt" optimize pass-order)
         (only-in "corpus.rkt" parser-groups))

(define asts
  (remove-duplicates
   (for*/list ([g (in-list parser-groups)] [t (in-list (cdr g))]
               [ast (in-value (with-handlers ([exn:fail? (lambda (_) #f)]) (parse-fhirpath t)))] #:when ast)
     ast)))
(define all-passes (map car pass-order))

;; law-problem : Program -> String | #f   what breaks the law for p, #f when nothing does
(define (law-problem p)
  (define t (ir->text p))
  (define q (with-handlers ([exn:fail? (lambda (e) (exn-message e))]) (text->ir t)))
  (cond [(string? q) (format "the text does not read: ~a" q)]
        [(not (equal? q p)) "read back, another program"]
        [(not (equal? (ir->text q) t)) "printed again, another text"]
        [else #f]))

(define checked 0)
(define escaped 0)
(define bad
  (for*/list ([ast (in-list asts)] [type (in-list '(#f Patient Observation Questionnaire))]
              [p0 (in-value (lower-program ast type))]
              [p (in-list (if (memq type '(#f Patient)) (list p0 (optimize p0 type all-passes)) (list p0)))]
              [why (in-value (begin (set! checked (add1 checked))
                                    (when (string-contains? (ir->text p) "#:datum") (set! escaped (add1 escaped)))
                                    (law-problem p)))]
              #:when why)
    (list ast type why)))
(printf "  ir text: ~a distinct ASTs, ~a programs (lowered with no type and three, and through every pass): ~a break the law, ~a escaped\n"
        (length asts) checked (length bad) escaped)
(for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~s\n" b))
(check-equal? (length bad) 0)
(check-equal? escaped 0 "FHIRPath's programs need no escape")
(check-true (> checked 50000))
