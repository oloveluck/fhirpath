#lang racket/base

;;; reference-notes.rkt — where HL7's Java FHIRPath engine reads an expression otherwise than the
;;; specification does.
;;;
;;; A guide's invariants are judged, nearly everywhere, by HL7's validator, and so by its FHIRPath
;;; engine. Where that engine departs from the specification an expression that is right, and
;;; holds here, fails there for every record or for some. `reference-notes` says so of an
;;; expression's text, for whoever writes the invariant (fsh reports them at the rule that applies
;;; it). Each rule is a departure that was MEASURED against the validator's own engine
;;; (fhir-examples' value-experiment: H, FHIRPath held to the reference; N, new guides judged by
;;; the reference), not a guess, and the table is short on purpose.
;;;
;;; A Note is a string: what the reference does with the expression, and what to write instead.

(require racket/contract racket/string racket/list)

(provide (contract-out [reference-notes (-> string? (listof string?))]))

;; without-strings : string -> string   the text with every string literal's characters (its quotes
;; too) made spaces: what is left is the expression's own words, at their places
(define (without-strings text)
  (define out (string-copy text))
  (let loop ([i 0] [in #f])
    (when (< i (string-length text))
      (define c (string-ref text i))
      (cond [(and in (char=? c #\\) (< (add1 i) (string-length text)))
             (string-set! out i #\space) (string-set! out (add1 i) #\space) (loop (+ i 2) in)]
            [in (string-set! out i #\space) (loop (add1 i) (if (char=? c in) #f in))]
            [(memv c '(#\' #\")) (string-set! out i #\space) (loop (add1 i) c)]
            [else (loop (add1 i) #f)])))
  out)

;; missing-functions : (listof (cons name advice))   functions of the specification the reference
;; does not have: an expression that calls one is refused there, whatever the record
(define missing-functions
  '(("toDate" . "compare the dates as they are, or take the part of the text that is the date (`toString().substring(0, 10)`)")
    ("toTime" . "compare the times as they are")))

;; missing-function-notes : string -> (listof Note)
(define (missing-function-notes words)
  (for/list ([f (in-list missing-functions)]
             #:when (regexp-match? (pregexp (format "(?<![A-Za-z0-9_])~a\\s*[(]" (car f))) words))
    (format "HL7's validator has no `~a()`: it reports the constraint as failed for every record. Instead, ~a"
            (car f) (cdr f))))

;; operator-before? : string index -> boolean   does what stands before position i make a `-` there
;; a sign (the start, an opening bracket, a comma, an operator, an operator word), not a subtraction?
(define (sign-at? words i)
  (define before (string-trim (substring words 0 i) #:left? #f))
  (or (string=? before "")
      (memv (string-ref before (sub1 (string-length before))) '(#\( #\, #\= #\< #\> #\~ #\| #\& #\+ #\- #\* #\/))
      (regexp-match? #px"(?<![A-Za-z0-9_.])(and|or|xor|implies|div|mod|in|contains)$" before)))

;; a-boolean-follows? : string index -> boolean   from position i to the end of the bracket it is
;; in, is there `and`, `or`, `xor` or `implies` at the same depth?
(define (a-boolean-follows? words i)
  (let loop ([j i] [depth 0])
    (cond [(>= j (string-length words)) #f]
          [(char=? (string-ref words j) #\() (loop (add1 j) (add1 depth))]
          [(char=? (string-ref words j) #\)) (and (> depth 0) (loop (add1 j) (sub1 depth)))]
          [(and (zero? depth) (regexp-match? #px"^(?<![A-Za-z0-9_.])(and|or|xor|implies)(?![A-Za-z0-9_])" words j)) #t]
          [else (loop (add1 j) depth)])))

;; negative-number-notes : string -> (listof Note)   a negative number that a Boolean operator
;; follows in the same bracket: the reference reads `x >= -0.3 and y` otherwise than
;; `(x >= -0.3) and y` (measured: false for x = -0.1, an error for `-1 < 1 and true`)
(define (negative-number-notes words)
  (if (for/or ([i (in-range (string-length words))])
        (and (char=? (string-ref words i) #\-)
             (< (add1 i) (string-length words))
             (char-numeric? (string-ref words (add1 i)))
             (sign-at? words i)
             (a-boolean-follows? words i)))
      (list "HL7's validator misreads a negative number that `and`, `or`, `xor` or `implies` follows (`x >= -0.3 and y` is false there for x = -0.1): put the comparison in brackets, `(x >= -0.3) and y`")
      '()))

;; unknown-escapes : string -> (listof string)   each backslash inside a string literal that
;; begins none of the grammar's escapes (`\.`, `\d`, `\s`), once, as written
(define (unknown-escapes text)
  (let loop ([i 0] [in #f] [found '()])
    (cond [(>= i (string-length text)) (reverse found)]
          [else
           (define c (string-ref text i))
           (cond [(and in (char=? c #\\) (< (add1 i) (string-length text)))
                  (define next (string-ref text (add1 i)))
                  (define escape (string c next))
                  (loop (+ i 2) in
                        (if (or (memv next '(#\` #\" #\' #\\ #\/ #\f #\n #\r #\t #\u)) (member escape found))
                            found
                            (cons escape found)))]
                 [in (loop (add1 i) (if (char=? c in) #f in) found)]
                 [(memv c '(#\' #\")) (loop (add1 i) c found)]
                 [else (loop (add1 i) #f found)])])))

;; escape-notes : string -> (listof Note)   the specification drops a backslash that begins no
;; escape (`'\.'` is the text `.`); the reference refuses the expression ("Unknown FHIRPath
;; character escape \."), and a constraint it cannot read fails for every record (measured:
;; fhir-examples' experiment N2, a regular expression written `matches('…(\.[0-9]+)?…')`)
(define (escape-notes text)
  (define found (unknown-escapes text))
  (if (null? found)
      '()
      (list (format "HL7's validator refuses a backslash in a string that begins no escape (~a: \"Unknown FHIRPath character escape\") and reports the constraint as failed for every record. In a regular expression double it: `\\\\.` for a literal dot, `\\\\d` for a digit (in an FSH `Expression:` string that is four backslashes), or use a class: `[.]`, `[0-9]`"
                    (string-join (map (lambda (e) (format "`~a`" e)) found) ", ")))))

;; reference-notes : string -> (listof Note)
(define (reference-notes text)
  (define words (without-strings text))
  (append (missing-function-notes words) (negative-number-notes words) (escape-notes text)))

(module+ test
  (require rackunit)
  (check-equal? (without-strings "a = 'x and \\' y' or b") (string-append "a = " (make-string 12 #\space) " or b"))
  ;; functions the reference lacks
  (check-equal? (length (reference-notes "a.toDate() >= b.toDate()")) 1)
  (check-regexp-match #rx"has no `toDate[(][)]`" (car (reference-notes "value.toDate() <= today()")))
  (check-equal? (reference-notes "name = 'toDate()'") '())
  (check-equal? (reference-notes "mytoDate()") '())
  ;; a negative number before a Boolean operator
  (check-equal? (length (reference-notes "value.value >= -0.3 and value.value <= 1.0")) 1)
  (check-equal? (length (reference-notes "component.all(value.value >= -0.3 and value.value <= 1.0)")) 1)
  (check-equal? (length (reference-notes "x > -1 or y")) 1)
  (check-equal? (length (reference-notes "-1 < x implies y")) 1)
  ;; in brackets, after the operator, a subtraction, in a string: nothing to say
  (check-equal? (reference-notes "(value.value >= -0.3) and (value.value <= 1.0)") '())
  (check-equal? (reference-notes "value.value <= 1.0 and value.value >= -0.3") '())
  (check-equal? (reference-notes "a - 1 > 0 and b") '())
  (check-equal? (reference-notes "code = '-1' and b") '())
  (check-equal? (reference-notes "x.exists() and y.empty()") '())
  ;; a backslash that begins no escape, inside a string
  (check-equal? (unknown-escapes "value.matches('^[0-9]+(\\.[0-9]+)?$')") '("\\."))
  (check-equal? (unknown-escapes "a.matches('\\d+\\s\\d+')") '("\\d" "\\s"))
  (check-regexp-match #rx"refuses a backslash in a string that begins no escape [(]`\\\\[.]`" (car (reference-notes "value.matches('(\\.[0-9]+)?')")))
  ;; the grammar's escapes, a doubled backslash, a class, and a backslash outside a string
  (check-equal? (reference-notes "value.matches('^[0-9]+(\\\\.[0-9]+)?$')") '())
  (check-equal? (reference-notes "name = 'it\\'s' or note = 'a\\nb\\u0041'") '())
  (check-equal? (reference-notes "value.matches('^[0-9]+([.][0-9]+)?$')") '()))
