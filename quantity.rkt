#lang racket/base

;;; quantity.rkt — FHIRPath's System.Quantity: a decimal and a unit. The unit is an expression of the
;;; UCUM language (the `ucum` package: what it means, its canonical form) or a calendar duration's word
;;; (`day`), which is FHIRPath's own. Here: the calendar words and the UCUM units the exact ones stand
;;; for, comparison and equivalence, addition in the left side's unit, rendering.

(require racket/contract
         (only-in (submod "value.rkt" unchecked) fp-quantity fp-quantity? fp-quantity-value fp-quantity-unit
                  fp-quantity-calendar?)
         (only-in (submod "decimal.rkt" unchecked) fp-decimal fp-decimal? decimal-cmp decimal->string decimal-add
                  decimal-sub decimal->exact decimal-precision integer->decimal parse-decimal)
         (only-in (submod ucum unchecked) ucum-canonical ucum-amount ucum-convert)
         (only-in "parser/ast.rkt" calendar-word?))

(provide
 (contract-out #:unprotected-submodule unchecked
  [make-quantity   (-> fp-decimal? string? fp-quantity?)]
  [calendar-unit?  (-> string? boolean?)]
  ;; calendar-ucum : String -> String   a calendar word's UCUM code for the exact-length ones
  ;; (week -> wk … millisecond -> ms, plurals too); any other unit unchanged
  [calendar-ucum   (-> string? string?)]
  [quantity-compare (-> fp-quantity? fp-quantity? (or/c -1 0 1 'empty))]
  [quantity-equiv?  (-> fp-quantity? fp-quantity? boolean?)]
  [quantity->string (-> fp-quantity? string?)]
  [quantity-add    (-> fp-quantity? fp-quantity? (or/c fp-quantity? #f))]
  [quantity-sub    (-> fp-quantity? fp-quantity? (or/c fp-quantity? #f))]))
;; In-package callers require (submod "quantity.rkt" unchecked): the same names without their
;; contracts (the contracts are for callers outside the package).

(define calendar-singular '("year" "month" "week" "day" "hour" "minute" "second" "millisecond"))
;; calendar-unit? : String -> Boolean   a calendar duration word, singular or plural (the grammar's)
(define (calendar-unit? u) (calendar-word? u))

;; plural -> singular; other strings unchanged
(define (normalize-calendar u)
  (cond [(member u calendar-singular) u]
        [(and (> (string-length u) 1) (char=? (string-ref u (sub1 (string-length u))) #\s)
              (member (substring u 0 (sub1 (string-length u))) calendar-singular))
         (substring u 0 (sub1 (string-length u)))]
        [else u]))

(define (make-quantity value unit)
  (fp-quantity value unit (calendar-unit? unit)))

;; calendar keyword -> its UCUM code (only the EXACT-length durations; year/month are variable and
;; are NOT convertible to UCUM a/mo, so they only compare to the same calendar keyword)
(define calendar->ucum
  (hash "week" "wk" "day" "d" "hour" "h" "minute" "min" "second" "s" "millisecond" "ms"))
(define (calendar-ucum u) (hash-ref calendar->ucum (normalize-calendar u) u))
(define (ucum-unit q)
  (define u (fp-quantity-unit q))
  (if (fp-quantity-calendar? q) (calendar-ucum u) u))

;; the comparability key when UCUM can't canonicalize (calendar year/month, unknown units)
(define (raw-key q) (if (fp-quantity-calendar? q) (normalize-calendar (fp-quantity-unit q)) (fp-quantity-unit q)))

;; canonicalize a quantity to (cons amount Dimension), or #f. A temperature's is exact, so 37 'Cel' is
;; 98.6 '[degF]'; an amount that is a float (most values of a logarithm, `[pH]`) decides no equality
;; and is #f: such a quantity compares with one of its own unit, by value
(define (canon q)
  (define amount (ucum-amount (decimal->exact (fp-quantity-value q)) (ucum-unit q)))
  (and amount (exact? (car amount)) amount))

;; -1|0|1|'empty (empty = not commensurable)
(define (quantity-compare a b)
  (define ca (canon a)) (define cb (canon b))
  (cond
    [(and ca cb (equal? (cdr ca) (cdr cb)))
     (cond [(< (car ca) (car cb)) -1] [(> (car ca) (car cb)) 1] [else 0])]
    [(equal? (raw-key a) (raw-key b)) (decimal-cmp (fp-quantity-value a) (fp-quantity-value b))]
    [else 'empty]))

;; equivalence: convert b into a's unit, round both to the least original decimal precision, compare
(define (quantity-equiv? a b)
  (define conv (convert-value b a))
  (and conv
       (let ([p (min (decimal-precision (fp-quantity-value a)) (decimal-precision (fp-quantity-value b)))])
         (= (round-to (decimal->exact (fp-quantity-value a)) p) (round-to conv p)))))
(define (convert-value b a)          ; b's magnitude expressed in a's unit, or #f
  (cond [(equal? (raw-key a) (raw-key b)) (decimal->exact (fp-quantity-value b))]
        [(ucum-convert (decimal->exact (fp-quantity-value b)) (ucum-unit b) (ucum-unit a)) => inexact->exact]
        [else #f]))
(define (round-to r p) (let ([f (expt 10 p)]) (/ (round (* r f)) f)))

(define (quantity-add a b) (qty-combine + a b))
(define (quantity-sub a b) (qty-combine - a b))
(define (qty-combine op a b)
  ;; add/subtract in a's unit when commensurable
  (define ca (ucum-canonical (ucum-unit a))) (define cb (ucum-canonical (ucum-unit b)))
  (and ca cb (equal? (cdr ca) (cdr cb))
       (let* ([va (decimal->exact (fp-quantity-value a))]
              [vb-in-a (/ (* (decimal->exact (fp-quantity-value b)) (car cb)) (car ca))]
              [r (op va vb-in-a)])
         (fp-quantity (fp-decimal r (guess-scale r)) (fp-quantity-unit a) (fp-quantity-calendar? a)))))
(define (guess-scale r) (let loop ([s 0]) (cond [(> s 8) 8] [(integer? (* r (expt 10 s))) s] [else (loop (add1 s))])))

;; render as `value 'unit'` (UCUM) or `value unit` (calendar duration, unquoted)
(define (quantity->string q)
  (define v (decimal->string (fp-quantity-value q)))
  (if (fp-quantity-calendar? q)
      (string-append v " " (fp-quantity-unit q))
      (string-append v " '" (fp-quantity-unit q) "'")))

(module+ test
  (require rackunit (only-in "decimal.rkt" parse-decimal))
  (define (q value unit) (make-quantity (parse-decimal value) unit))
  (check-equal? (quantity-compare (q "1" "kg") (q "1000" "g")) 0)
  (check-equal? (quantity-compare (q "7" "days") (q "1" "wk")) 0)
  (check-equal? (quantity-compare (q "1" "kg") (q "1" "s")) 'empty)
  ;; a unit in round brackets; a text that is no unit, comparable with itself alone
  (check-equal? (quantity-compare (q "24" "mg/(kg.d)") (q "1" "mg/kg/h")) 0)
  (check-equal? (quantity-compare (q "1" "g/12h") (q "2" "g/12h")) -1)
  (check-equal? (quantity-compare (q "1" "g/12h") (q "1" "g/(12.h)")) 'empty)
  ;; temperatures are scales: compared through what they measure, not added across scales
  (check-equal? (quantity-compare (q "37" "Cel") (q "98.6" "[degF]")) 0)
  (check-equal? (quantity-compare (q "38.5" "Cel") (q "100.4" "[degF]")) 1)
  (check-equal? (quantity-compare (q "37" "Cel") (q "37" "s")) 'empty)
  (check-false (quantity-add (q "37" "Cel") (q "1" "[degF]")))
  (check-equal? (quantity-compare (q "7.4" "[pH]") (q "7.35" "[pH]")) 1)
  (check-equal? (quantity-compare (q "7.4" "[pH]") (q "0.04" "umol/L")) 'empty)
  (check-true (quantity-equiv? (q "7.4" "[pH]") (q "0.04" "umol/L")))
  ;; an arbitrary unit compares with itself alone; a prefix on a unit that takes none is no unit
  (check-equal? (quantity-compare (q "5" "m[IU]/mL") (q "5" "[IU]/L")) 0)
  (check-equal? (quantity-compare (q "1" "[IU]") (q "1" "mol")) 'empty)
  (check-equal? (quantity-compare (q "1" "k[in_i]") (q "1000" "[in_i]")) 'empty)
  (check-equal? (quantity->string (quantity-add (q "1" "kg") (q "500" "g"))) "1.5 'kg'"))
