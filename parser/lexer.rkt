#lang racket/base

;;; lexer.rkt — THE TOKENIZER of FHIRPath: text -> the tokens the parser reads, written by hand.
;;;
;;; It scans the string a character at a time and cuts each token out once. What a token is, is
;;; published as rules (lexer-rules.rkt, a lexer generated from them, which follows the lexical
;;; rules of HL7's fhirpath.g4); that module is not what runs, this one is, and
;;; tests/lexer-test.rkt holds the two to one answer for every text of the corpus and every short
;;; string: the same tokens — type, value, line, column, position, span — or the same lex error,
;;; word for word, at the same place.
;;;
;;; A Token is a `tok` (token.rkt): its type, value, position, line, column and span, the places
;;; counted as a port that counts lines counts them (`\r\n` one position, a tab to the next
;;; multiple of 8), so that they are the places the rules' lexer gives.
;;; White space and comments are no tokens here (the rules make skipped tokens of them).
;;;
;;; Text that is no token is a lex diagnostic at the character where it starts, quoting from there
;;; to the next space: "unrecognized text `@@`".

(require racket/contract
         "token.rkt"
         (only-in fhir/diagnostic diagnostic loc raise-diagnostic)
         (only-in "ast.rkt" date-lit datetime-lit time-lit long-lit))

(provide (contract-out
          ;; tokenize : String -> (listof Token)   raises exn:fail:diagnostic at text that is no token
          [tokenize (-> string? list?)]))

;; ---- the words and marks that are tokens of their own -------------------------------------------
;; words : String -> (cons type val) | #f   a word the grammar writes as a literal, or a Boolean
(define literal-words
  '("implies" "and" "or" "xor" "in" "contains" "is" "as" "div" "mod" "sort" "asc" "desc"
    "year" "month" "week" "day" "hour" "minute" "second" "millisecond"
    "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds"))
(define words
  (for/fold ([h (hash "true" (cons 'BOOL #t) "false" (cons 'BOOL #f))]) ([w (in-list literal-words)])
    (hash-set h w (cons (string->symbol w) w))))

;; marks : a vector by character code -> (cons type val) | #f   the one-character marks
(define marks
  (let ([v (make-vector 128 #f)])
    (for ([m (in-list '("." "[" "]" "(" ")" "," ";" "{" "}" ":" "|" "&" "+" "-" "*" "/" "=" "<" ">" "~" "%"))])
      (vector-set! v (char->integer (string-ref m 0)) (cons (string->symbol m) m)))
    v))
(define (literal s) (cons (string->symbol s) s))
(define less-equal (literal "<=")) (define greater-equal (literal ">="))
(define not-equal (literal "!=")) (define not-equivalent (literal "!~"))
(define special-variables (map literal '("$this" "$index" "$total")))

;; ---- characters ---------------------------------------------------------------------------------
(define (digit? c) (char<=? #\0 c #\9))
(define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\_)))
(define (word-char? c) (or (letter? c) (digit? c)))
(define (hex? c) (or (digit? c) (char<=? #\a c #\f) (char<=? #\A c #\F)))
(define (space? c) (or (char=? c #\space) (char=? c #\tab) (char=? c #\return) (char=? c #\newline)))

;; ---- places -------------------------------------------------------------------------------------
;; walk : String Nat Nat line column position -> (values line column position)
;; the place after the characters [from, to), as a port that counts lines moves: `\r` and `\n` end
;; a line (a `\n` straight after a `\r` is the same line end, and no position); a tab moves the
;; column to the next multiple of 8
(define (walk s from to line col pos)
  (let loop ([k from] [line line] [col col] [pos pos])
    (cond
      [(= k to) (values line col pos)]
      [else
       (define c (string-ref s k))
       (cond
         [(char=? c #\newline)
          (if (and (> k 0) (char=? (string-ref s (sub1 k)) #\return))
              (loop (add1 k) line col pos)
              (loop (add1 k) (add1 line) 0 (add1 pos)))]
         [(char=? c #\return) (loop (add1 k) (add1 line) 0 (add1 pos))]
         [(char=? c #\tab) (loop (add1 k) line (+ (- col (remainder col 8)) 8) (add1 pos))]
         [else (loop (add1 k) line (add1 col) (add1 pos))])])))

;; ---- what is no token ---------------------------------------------------------------------------
;; rest-of-word : String Nat Nat -> String   the characters from `from`, at most `most`, up to the
;; next space
(define (rest-of-word s from most)
  (define end (min (string-length s) (+ from most)))
  (let loop ([k from])
    (if (or (= k end) (space? (string-ref s k))) (substring s from k) (loop (add1 k)))))

;; unrecognized! : String Nat line column position -> (does not return)
;; the character at i begins no token: the diagnostic quotes from it to the next space
(define (unrecognized! s i line col pos)
  (define text (string-append (string (string-ref s i)) (rest-of-word s (add1 i) 40)))
  (raise-diagnostic
   (diagnostic 'fhirpath 'lex 'error
               (format "unrecognized text `~a`~a" text
                       (if (char=? (string-ref text 0) #\") " (a string is written in single quotes: 'text')" ""))
               (loc #f line (add1 col) pos (string-length text)))))

;; no-character! : String Nat line column position -> (does not return)
;; a quoted text whose `\uXXXX` names half of a surrogate pair, which is no character a string
;; holds: said as the rules' lexer says it, at the quote, quoting the word after the text
(define (no-character! s end line col pos)
  (raise-diagnostic
   (diagnostic 'fhirpath 'lex 'error
               (format "unrecognized text `~a`" (rest-of-word s end 30))
               (loc #f line (add1 col) pos #f))))

;; ---- quoted texts -------------------------------------------------------------------------------
;; closing : String Nat Char -> Nat | #f   one past the quote that ends the text opened at i.
;; A backslash keeps the character after it; the text ends at the first quote none keeps. Where
;; no such quote is left in the text it ends at the LAST quote a backslash keeps (the g4's
;; `'(ESC | .)*? '` as ANTLR reads it), and where there is none of those either it is no token.
(define (closing s i quote)
  (define n (string-length s))
  (let loop ([j (add1 i)] [kept #f])
    (cond
      [(>= j n) kept]
      [else
       (define c (string-ref s j))
       (cond
         [(char=? c quote) (add1 j)]
         [(char=? c #\\)
          (cond [(= (add1 j) n) kept]
                [(char=? (string-ref s (add1 j)) quote) (loop (+ j 2) (+ j 2))]
                [else (loop (+ j 2) kept)])]
         [else (loop (add1 j) kept)])])))

;; unescaped : String Nat Nat (-> none) -> String   the text [from, to) with its escapes read:
;; `\uXXXX` the character of that code — two that are the halves of a surrogate pair the one
;; character they name; `fail` is called for a half alone, which names none —, `\n` `\t` `\r` `\f`
;; the control characters, any other `\c` the character c; a backslash that ends the text stays
(define (unescaped s from to fail)
  (cond
    [(not (for/or ([k (in-range from to)]) (char=? (string-ref s k) #\\))) (substring s from to)]
    [else
     (define out (open-output-string))
     (let loop ([k from])
       (when (< k to)
         (define c (string-ref s k))
         (cond
           [(and (char=? c #\\) (< (add1 k) to))
            (define e (string-ref s (add1 k)))
            (cond
              [(and (char=? e #\u) (<= (+ k 6) to)
                    (hex? (string-ref s (+ k 2))) (hex? (string-ref s (+ k 3)))
                    (hex? (string-ref s (+ k 4))) (hex? (string-ref s (+ k 5))))
               (define code (string->number (substring s (+ k 2) (+ k 6)) 16))
               (cond
                 [(not (<= #xD800 code #xDFFF)) (write-char (integer->char code) out) (loop (+ k 6))]
                 ;; the halves of a surrogate pair, one after the other, name one character
                 [(and (<= code #xDBFF) (<= (+ k 12) to)
                       (char=? (string-ref s (+ k 6)) #\\) (char=? (string-ref s (+ k 7)) #\u)
                       (hex? (string-ref s (+ k 8))) (hex? (string-ref s (+ k 9)))
                       (hex? (string-ref s (+ k 10))) (hex? (string-ref s (+ k 11)))
                       (<= #xDC00 (string->number (substring s (+ k 8) (+ k 12)) 16) #xDFFF))
                  (define low (string->number (substring s (+ k 8) (+ k 12)) 16))
                  (write-char (integer->char (+ #x10000 (* #x400 (- code #xD800)) (- low #xDC00))) out)
                  (loop (+ k 12))]
                 [else (fail)])]
              [else
               (write-char (case e [(#\n) #\newline] [(#\t) #\tab] [(#\r) #\return] [(#\f) #\page] [else e]) out)
               (loop (+ k 2))])]
           [else (write-char c out) (loop (add1 k))])))
     (get-output-string out)]))

;; ---- dates and times ----------------------------------------------------------------------------
;; digits? : String Nat Nat -> Boolean   `count` digits stand at k
(define (digits? s k count)
  (and (<= (+ k count) (string-length s))
       (for/and ([j (in-range k (+ k count))]) (digit? (string-ref s j)))))
;; is? : String Nat Char -> Boolean   the character at k is c
(define (is? s k c) (and (< k (string-length s)) (char=? (string-ref s k) c)))

;; time-end : String Nat -> Nat | #f   one past the time format at k — hh(:mm(:ss(.f+)?)?)? —
;; each part taken only whole; #f when no hour stands there
(define (time-end s k)
  (and (digits? s k 2)
       (let ([k (+ k 2)])
         (if (and (is? s k #\:) (digits? s (add1 k) 2))
             (let ([k (+ k 3)])
               (if (and (is? s k #\:) (digits? s (add1 k) 2))
                   (let ([k (+ k 3)])
                     (if (and (is? s k #\.) (digits? s (add1 k) 1))
                         (let loop ([k (+ k 2)]) (if (digits? s k 1) (loop (add1 k)) k))
                         k))
                   k))
             k))))
;; date-end : String Nat -> Nat | #f   one past the date format at k: yyyy(-mm(-dd)?)?
(define (date-end s k)
  (and (digits? s k 4)
       (let ([k (+ k 4)])
         (if (and (is? s k #\-) (digits? s (add1 k) 2))
             (let ([k (+ k 3)])
               (if (and (is? s k #\-) (digits? s (add1 k) 2)) (+ k 3) k))
             k))))
;; zone-end : String Nat -> Nat   one past the zone at k (`Z`, `+hh:mm`, `-hh:mm`), else k
(define (zone-end s k)
  (cond [(is? s k #\Z) (add1 k)]
        [(and (or (is? s k #\+) (is? s k #\-)) (digits? s (add1 k) 2) (is? s (+ k 3) #\:) (digits? s (+ k 4) 2)) (+ k 6)]
        [else k]))

;; ---- the tokenizer ------------------------------------------------------------------------------
(define (tokenize s)
  (define n (string-length s))
  (let loop ([i 0] [line 1] [col 0] [pos 1] [acc '()])
    ;; plain : type val Nat -> the loop past a token ending at j that holds no line end and no tab
    (define-syntax-rule (plain type val j)
      (let ([end j])
        (loop end line (+ col (- end i)) (+ pos (- end i))
              (cons (tok type val pos line col (- end i)) acc))))
    ;; spread : type val Nat -> the same for a token that may hold line ends and tabs
    (define-syntax-rule (spread type val j)
      (let ([end j])
        (let-values ([(line* col* pos*) (walk s i end line col pos)])
          (loop end line* col* pos* (cons (tok type val pos line col (- pos* pos)) acc)))))
    ;; skip : Nat -> the loop past text that is no token (a comment)
    (define-syntax-rule (skip j)
      (let ([end j])
        (let-values ([(line* col* pos*) (walk s i end line col pos)])
          (loop end line* col* pos* acc))))
    (cond
      [(= i n) (reverse acc)]
      [else
       (define c (string-ref s i))
       (define next (and (< (add1 i) n) (string-ref s (add1 i))))
       (cond
         [(char=? c #\space) (loop (add1 i) line (add1 col) (add1 pos) acc)]
         [(space? c) (skip (add1 i))]
         ;; a word: a literal of the grammar, a Boolean, or an identifier
         [(letter? c)
          (define end (let scan ([j (add1 i)]) (if (and (< j n) (word-char? (string-ref s j))) (scan (add1 j)) j)))
          (define word (substring s i end))
          (define known (hash-ref words word #f))
          (if known
              (plain (car known) (cdr known) end)
              (plain 'IDENTIFIER (string->symbol word) end))]
         ;; a number: digits, digits.digits, or a Long, digitsL
         [(digit? c)
          (define whole (let scan ([j (add1 i)]) (if (and (< j n) (digit? (string-ref s j))) (scan (add1 j)) j)))
          (cond
            [(and (is? s whole #\.) (digits? s (add1 whole) 1))
             (define end (let scan ([j (+ whole 2)]) (if (and (< j n) (digit? (string-ref s j))) (scan (add1 j)) j)))
             (plain 'NUMBER (substring s i end) end)]
            [(is? s whole #\L) (plain 'LONG (long-lit (substring s i whole)) (add1 whole))]
            [else (plain 'NUMBER (substring s i whole) whole)])]
         ;; a string
         [(char=? c #\')
          (define end (closing s i #\'))
          (unless end (unrecognized! s i line col pos))
          (spread 'STRING (unescaped s (add1 i) (sub1 end) (lambda () (no-character! s end line col pos))) end)]
         ;; a delimited identifier
         [(char=? c #\`)
          (define end (closing s i #\`))
          (unless end (unrecognized! s i line col pos))
          (spread 'IDENTIFIER
                  (string->symbol (unescaped s (add1 i) (sub1 end) (lambda () (no-character! s end line col pos))))
                  end)]
         ;; a comment, or the mark `/`
         [(and (char=? c #\/) (eqv? next #\/))
          (skip (let scan ([j (+ i 2)])
                  (if (and (< j n) (not (char=? (string-ref s j) #\newline)) (not (char=? (string-ref s j) #\return)))
                      (scan (add1 j))
                      j)))]
         [(and (char=? c #\/) (eqv? next #\*)
               (let scan ([j (+ i 2)])
                 (cond [(>= (add1 j) n) #f]
                       [(and (char=? (string-ref s j) #\*) (char=? (string-ref s (add1 j)) #\/)) (+ j 2)]
                       [else (scan (add1 j))])))
          => (lambda (end) (skip end))]
         ;; a time, a date, a date and time
         [(char=? c #\@)
          (cond
            [(eqv? next #\T)
             (define end (time-end s (+ i 2)))
             (unless end (unrecognized! s i line col pos))
             (plain 'TIME (time-lit (substring s (+ i 2) end)) end)]
            [(date-end s (add1 i))
             => (lambda (date)
                  (cond
                    [(is? s date #\T)
                     (define time (time-end s (add1 date)))
                     (define end (if time (zone-end s time) (add1 date)))
                     (plain 'DATETIME (datetime-lit (substring s (add1 i) end)) end)]
                    [else (plain 'DATE (date-lit (substring s (add1 i) date)) date)]))]
            [else (unrecognized! s i line col pos)])]
         ;; the marks of two characters, then of one
         [(and (char=? c #\<) (eqv? next #\=)) (plain (car less-equal) (cdr less-equal) (+ i 2))]
         [(and (char=? c #\>) (eqv? next #\=)) (plain (car greater-equal) (cdr greater-equal) (+ i 2))]
         [(and (char=? c #\!) (eqv? next #\=)) (plain (car not-equal) (cdr not-equal) (+ i 2))]
         [(and (char=? c #\!) (eqv? next #\~)) (plain (car not-equivalent) (cdr not-equivalent) (+ i 2))]
         [(and (char<? c #\u80) (vector-ref marks (char->integer c)))
          => (lambda (mark) (plain (car mark) (cdr mark) (add1 i)))]
         ;; $this, $index, $total
         [(and (char=? c #\$)
               (for/first ([v (in-list special-variables)]
                           #:when (let ([end (+ i (string-length (cdr v)))])
                                    (and (<= end n) (string=? (substring s i end) (cdr v)))))
                 v))
          => (lambda (v) (plain (car v) (cdr v) (+ i (string-length (cdr v)))))]
         [else (unrecognized! s i line col pos)])])))

(module+ test
  (require rackunit (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic->string)
           )
  (define (kinds s) (map tok-type (tokenize s)))
  (define (values-of s) (map tok-val (tokenize s)))
  (define (said s)
    (with-handlers ([exn:fail:diagnostic? (lambda (e) (diagnostic->string (exn:fail:diagnostic-diagnostic e)))])
      (tokenize s) #f))
  ;; words: literals of the grammar, Booleans, identifiers
  (check-equal? (kinds "Patient.name and true") '(IDENTIFIER |.| IDENTIFIER and BOOL))
  (check-equal? (values-of "Patient.name and true") '(Patient "." name "and" #t))
  (check-equal? (kinds "days day daysx _x1 trueish") '(days day IDENTIFIER IDENTIFIER IDENTIFIER))
  ;; numbers
  (check-equal? (values-of "1 1.50 42L 1. 1.x") (list "1" "1.50" (long-lit "42") "1" "." "1" "." 'x))
  (check-equal? (kinds "1.5L") '(NUMBER IDENTIFIER))
  ;; strings and delimited identifiers, their escapes read
  (check-equal? (values-of "'a\\'b' 'x\\n\\u0041\\q' `a b` `c\\`d`") (list "a'b" "x\nAq" '|a b| '|c`d|))
  ;; no unescaped quote ends it: it ends at the last escaped one
  (check-equal? (values-of "'a\\'") (list "a\\"))
  (check-equal? (values-of "'a\\'b") (list "a\\" 'b))
  (check-equal? (values-of "'a\\'b\\'c") (list "a'b\\" 'c))
  ;; dates and times: each part whole, or left out
  (check-equal? (values-of "@2014 @2014-01 @2014-01-25 @2014-01-2")
                (list (date-lit "2014") (date-lit "2014-01") (date-lit "2014-01-25") (date-lit "2014-01") "-" "2"))
  (check-equal? (values-of "@2014T @2014-01-25T14:30:00.559Z @2014-01-25T14:30+01:00 @2014T12+1")
                (list (datetime-lit "2014T") (datetime-lit "2014-01-25T14:30:00.559Z") (datetime-lit "2014-01-25T14:30+01:00")
                      (datetime-lit "2014T12") "+" "1"))
  (check-equal? (values-of "@T12 @T12:30:00.5 @T12:3") (list (time-lit "12") (time-lit "12:30:00.5") (time-lit "12") ":" "3"))
  ;; marks; comments and space are no tokens
  (check-equal? (kinds "a<=b!=c!~d>=e % x // c\n/* c */ ; /* open") '(IDENTIFIER <= IDENTIFIER != IDENTIFIER !~ IDENTIFIER >= IDENTIFIER % IDENTIFIER |;| / * IDENTIFIER))
  (check-equal? (kinds "$this.$index $totalx") '($this |.| $index $total IDENTIFIER))
  ;; places: lines end at \n, \r, \r\n (one position); a tab moves to the next multiple of 8
  (define (places s) (for/list ([t (in-list (tokenize s))]) (list (tok-line t) (tok-column t) (tok-offset t) (tok-span t))))
  (check-equal? (places "a\r\nbc\td 'x\r\ny'") '((1 0 1 1) (2 0 3 2) (2 8 6 1) (2 10 8 5)))
  ;; what is no token
  (check-equal? (said "a ## x") "<input>:1:3: fhirpath lex error: unrecognized text `##`")
  (check-equal? (said "@@") "<input>:1:1: fhirpath lex error: unrecognized text `@@`")
  (check-equal? (said "x = \"a\"") "<input>:1:5: fhirpath lex error: unrecognized text `\"a\"` (a string is written in single quotes: 'text')")
  (check-equal? (said "'abc def") "<input>:1:1: fhirpath lex error: unrecognized text `'abc`")
  (check-equal? (said "café") "<input>:1:4: fhirpath lex error: unrecognized text `é`")
  (check-equal? (said "a\fb") "<input>:1:2: fhirpath lex error: unrecognized text `\fb`")
  (check-equal? (said "'\\uD800' x") "<input>:1:1: fhirpath lex error: unrecognized text ``")
  ;; … but the two halves of a pair, one after the other, are the character
  (check-equal? (values-of "'\\uD83D\\uDD25'") (list "\U1F525")))
