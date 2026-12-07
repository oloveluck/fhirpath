#lang racket/base

;;; corpus.rkt — the texts the parser's and the tokenizer's tests ask about (tests/descent-test.rkt,
;;; tests/lexer-test.rkt, tests/antlr-test.rkt): one list of groups, so the three published forms
;;; (the brag grammar, the token rules, HL7's fhirpath.g4 as ANTLR reads it) are held to the code in
;;; use over the same texts.
;;;
;;; For the parser (`parser-groups`):
;;;   - every expression of HL7's suites (R4 and R5), valid and invalid;
;;;   - every FHIRPath expression of the core packages and the guides in fhir-spec: each
;;;     SearchParameter's `expression` and each StructureDefinition constraint's;
;;;   - generated: expressions grown from the grammar's productions (every operator, literal and
;;;     postfix form, keywords and calendar words as names, type tests with what may follow one,
;;;     nesting), each of those with one token removed, doubled, swapped or replaced, and token
;;;     soups that are mostly not FHIRPath;
;;;   - a number and the words that are operators and names (`5 is in desc`): every arrangement of
;;;     up to four such tokens, bare and as a sort key, and longer ones at random;
;;;   - a type test and what follows it (`a is T . f ( ) + 1`): after `a is T`, every arrangement of
;;;     up to three of fourteen tokens and of four of the eight that matter most there, and longer
;;;     ones at random;
;;;   - EVERY sequence of one or two tokens, one token of each kind, and every sequence of three
;;;     over one token of each kind the grammar tells apart (one operator of a level).
;;; For the tokenizer (`lexical-groups`), besides those:
;;;   - EVERY string of up to four characters over one character of each kind the token rules tell
;;;     apart (`alphabet`);
;;;   - pieces of tokens run together at random (parts of dates and times, quotes and escapes,
;;;     words that are literals, marks), with and without space between.
;;; Everything random is drawn from one generator with a fixed seed, so a failure repeats.

(require racket/list racket/file racket/string
         (only-in fhir/package read-package)
         (only-in fhir/spec-package spec-package-path))

(provide kinds probe-kinds told-apart alphabet
         suite-texts package-texts
         parser-groups lexical-groups
         arrangements)

;; ---- one token of each kind -------------------------------------------------------------------------
(define calendar-words
  '("year" "month" "week" "day" "hour" "minute" "second" "millisecond"
    "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds"))
;; kinds : one text for each kind of token the tokenizer makes
(define kinds
  (append
   '("x" "5" "7L" "'s'" "true" "@2014" "@2014-01-25T14:30:00Z" "@T12:00" "%" "." "(" ")" "[" "]" "{" "}" "," ";" ":"
     "+" "-" "*" "/" "&" "|" "=" "!=" "~" "!~" "<=" ">=" "<" ">" "and" "or" "xor" "implies" "in" "contains" "is" "as"
     "div" "mod" "asc" "desc" "sort" "$this" "$index" "$total")
   calendar-words))
;; probe-kinds : the kinds to try after a text's last token when asking brag whether the text ran
;; out (descent-test): every kind, the calendar words by one of them (the grammar has one rule for
;; the sixteen, `calendar-word`, so what one does after a token the others do)
(define probe-kinds (filter (lambda (k) (or (equal? k "day") (not (member k calendar-words)))) kinds))
;; told-apart : one token of each kind the grammar tells apart (one operator of a level)
(define told-apart
  '("x" "5" "7L" "'s'" "true" "@2014" "%" "." "(" ")" "[" "]" "{" "}" "," ";" ":"
    "+" "*" "|" "=" "<" "and" "in" "is" "desc" "sort" "$this" "day"))

;; ---- the HL7 suites -----------------------------------------------------------------------------
(define (unescape-xml s)
  (for/fold ([s s]) ([e (in-list '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("&apos;" . "'") ("&amp;" . "&")))])
    (string-replace s (car e) (cdr e))))
(define suite-texts
  (for*/list ([f (in-list '("tests-fhir-r4.xml" "tests-fhir-r5.xml"))]
              [m (in-list (regexp-match* #px"<expression[^>]*>([^<]*)</expression>"
                                         (file->string (collection-file-path (string-append "tests/vendor/" f) "fhirpath"))
                                         #:match-select cadr))])
    (unescape-xml m)))

;; ---- the packages ---------------------------------------------------------------------------------
;; package-expressions : path -> (listof String)   SearchParameter and constraint expressions
(define (package-expressions tgz)
  (define-values (_m resources examples)
    (read-package tgz #:select (lambda (name) (regexp-match? #rx"(SearchParameter|StructureDefinition)-" name))))
  (define (walk v)
    (cond [(hash? v) (append (let ([e (hash-ref v 'expression #f)]) (if (and (string? e) (or (hash-has-key? v 'key) (hash-has-key? v 'base))) (list e) '()))
                             (append-map walk (hash-values v)))]
          [(list? v) (append-map walk v)]
          [else '()]))
  (append-map (lambda (r) (walk (if (pair? r) (cdr r) r))) (append resources examples)))
(define package-names
  '("hl7.fhir.r4.core.tgz" "hl7.fhir.r5.core.tgz" "hl7.fhir.us.core.tgz" "hl7.fhir.uv.ips.tgz"
    "hl7.fhir.us.mcode-4.0.0.tgz" "hl7.fhir.uv.crmi-2.0.0.tgz"))
;; package-texts : (listof String)   empty where fhir-spec is not installed
(define package-texts
  (append* (for*/list ([n (in-list package-names)] [p (in-value (spec-package-path n #:optional? #t))] #:when p)
             (package-expressions p))))

;; ---- generated -------------------------------------------------------------------------------------
(define rng (make-pseudo-random-generator))
(parameterize ([current-pseudo-random-generator rng]) (random-seed 20261114))
(define (pick xs) (list-ref xs (random (length xs) rng)))
(define (chance n) (< (random 100 rng) n))
(define names '("name" "given" "Patient" "value" "code" "as" "is" "in" "contains" "`div`" "_x1" "System"
                "asc" "desc" "sort" "day" "years"))
(define (gen-literal)
  (pick (list "1" "0.50" "42L" "'text'" "'a\\'b'" "true" "false" "@2014-01-25" "@2014-01-25T14:30:00Z" "@T12:00"
              "{}" "4 'mg'" "5 days" "1 year" "2.5 'cm'" "%context" "%`us-zip`" "% sort" "%'a b'" "$this" "$index" "$total")))
(define binary-ops '("implies" "or" "xor" "and" "in" "contains" "=" "!=" "~" "!~" "<=" ">=" "<" ">" "|" "+" "-" "&" "*" "/" "div" "mod"))
(define (gen-expr depth)
  (cond
    [(or (<= depth 0) (chance 25)) (if (chance 50) (gen-literal) (pick names))]
    [else
     (case (random 11 rng)
       [(0 1) (format "~a ~a ~a" (gen-expr (sub1 depth)) (pick binary-ops) (gen-expr (sub1 depth)))]
       [(2) (format "~a.~a" (gen-expr (sub1 depth)) (pick (append names '("$this" "$index"))))]
       [(3) (format "~a.~a(~a)" (gen-expr (sub1 depth)) (pick '("where" "exists" "as" "is" "ofType" "iif" "contains" "day"))
                    (string-join (for/list ([_ (in-range (random 3 rng))]) (gen-expr (sub1 depth))) ", "))]
       [(4) (format "~a[~a]" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))]
       [(5) (format "(~a)" (gen-expr (sub1 depth)))]
       [(6) (format "~a~a" (pick '("-" "+")) (gen-expr (sub1 depth)))]
       [(7) (format "~a ~a ~a" (gen-expr (sub1 depth)) (pick '("is" "as"))
                    (pick '("Quantity" "System.Integer" "FHIR.string" "is" "sort" "day" "FHIR.sort")))]
       ;; 3.0.0: sort() keys with a direction, and instance selectors
       [(8) (format "~a.sort(~a)" (gen-expr (sub1 depth))
                    (string-join (for/list ([_ (in-range (random 3 rng))])
                                   (format "~a~a" (gen-expr (sub1 depth)) (pick '("" " asc" " desc"))))
                                 ", "))]
       [(9) (format "~a { ~a }" (pick '("Coding" "FHIR.Coding" "Period" "System.Quantity" "as" "sort" "FHIR.day"))
                    (if (chance 20) ":"
                        (string-join (for/list ([_ (in-range (add1 (random 3 rng)))])
                                       (format "~a: ~a" (pick names) (gen-expr (sub1 depth))))
                                     ", ")))]
       [else (format "~a(~a)" (pick '("today" "now" "iif" "where")) (gen-expr (sub1 depth)))])]))
;; a token soup: the pieces of FHIRPath, in no particular order
(define pieces (append binary-ops names '("." "(" ")" "[" "]" "," ";" "{" "}" ":" "1" "7L" "'s'" "@2014" "%" "%x" "$this" "5" "days" "'mg'" "is" "as")))
(define (gen-soup) (string-join (for/list ([_ (in-range (add1 (random 7 rng)))]) (pick pieces)) " "))

(define generated-texts (for/list ([_ (in-range 3000)]) (gen-expr 4)))

;; each generated expression with one token removed, doubled, swapped with the next or replaced
(define (mutant text)
  (define tokens (string-split text))
  (cond
    [(null? tokens) text]
    [else
     (define i (random (length tokens) rng))
     (define-values (before from) (split-at tokens i))
     (string-join
      (case (random 4 rng)
        [(0) (append before (cdr from))]
        [(1) (append before (list (car from)) from)]
        [(2) (if (pair? (cdr from)) (append before (list (cadr from) (car from)) (cddr from)) (append before (cdr from)))]
        [else (append before (list (pick kinds)) (cdr from))])
      " ")]))
(define mutant-texts (map mutant generated-texts))
(define soup-texts (for/list ([_ (in-range 3000)]) (gen-soup)))

;; ---- a number, and the words that are operators and names ------------------------------------------
;; (the brag grammar once let any name be a number's unit, and these texts read two ways)
;; arrangements : (listof X) Nat -> (listof (listof X))   every sequence of n of them
(define (arrangements pieces n)
  (if (zero? n) '(()) (for*/list ([rest (in-list (arrangements pieces (sub1 n)))] [p (in-list pieces)]) (cons p rest))))
(define word-pieces '("5" "is" "in" "desc" "+" "x" "."))
(define short-word-texts
  (append*
   (for*/list ([n (in-range 1 5)] [a (in-list (arrangements word-pieces n))])
     (define text (string-join a " "))
     (list text (string-append "x.sort(" text ")")))))
(define more-word-pieces '("5" "is" "as" "in" "contains" "asc" "desc" "+" "-" "x" "." "," "(" ")" "5" "is" "in" "days" "mg"))
(define long-word-texts
  (for/list ([_ (in-range 1500)])
    (define text (string-join (for/list ([_ (in-range (+ 4 (random 9 rng)))]) (pick more-word-pieces)) " "))
    (if (chance 50) (string-append "x.sort(" text ")") text)))
(define word-texts (append short-word-texts long-word-texts))

;; ---- a type test and what follows it --------------------------------------------------------------
;; (the g4's type test takes a type on its right, not an expression: what follows applies to the
;; test, and a `.name` goes on with the type's name unless a `(` follows it)
(define typed-pieces '("." "x" "(" ")" "[" "]" "*" "+" "is" "-" "$this" "sort" "5" "|"))
(define (after-type-test pieces n)
  (for/list ([a (in-list (arrangements pieces n))]) (string-join (append '("a" "is" "T") a) " ")))
(define short-typed-texts
  (append (append* (for/list ([n (in-range 0 4)]) (after-type-test typed-pieces n)))
          (after-type-test '("." "x" "(" ")" "[" "*" "+" "is") 4)))
;; longer ones: a type test, then tails that may follow one, and in two of five one token changed
(define typed-tails
  '(". x" ". f ( )" ". f ( b )" ". $this" ". sort" ". sort ( c desc )" "[ 0 ]" "* b" "/ 2" "div 2" "+ c" "- - d" "& e"
    "is U" "as S . T" "| e" "= f" "and g" ". x . y" ". day"))
(define long-typed-texts
  (for/list ([_ (in-range 3000)])
    (define tokens
      (string-split
       (string-join (append (list (pick '("a" "- a" "a + b" "a | b" "a = b" "x . sort ( a")) (pick '("is" "as")) (pick '("T" "S . T" "sort" "day")))
                            (for/list ([_ (in-range (+ 1 (random 5 rng)))]) (pick typed-tails)))
                    " ")))
    (define changed
      (cond
        [(chance 60) tokens]
        [else
         (define i (random (length tokens) rng))
         (define-values (before from) (split-at tokens i))
         (if (chance 50) (append before (cdr from)) (append before (list (pick typed-pieces)) (cdr from)))]))
    (string-join (if (equal? (car tokens) "x") (append changed '(")")) changed) " ")))
(define typed-texts (append short-typed-texts long-typed-texts))

;; ---- every short sequence ----------------------------------------------------------------------------
(define (sequences pieces n) (map (lambda (a) (string-join a " ")) (arrangements pieces n)))

;; parser-groups : (listof (cons label (listof String)))   the texts the parser's tests ask about
(define parser-groups
  (list (cons "HL7 suites" suite-texts)
        (cons "packages" package-texts)
        (cons "generated expressions" generated-texts)
        (cons "generated expressions, one token changed" mutant-texts)
        (cons "token soups" soup-texts)
        (cons "a number and the words that are operators and names" word-texts)
        (cons "a type test and what follows it" typed-texts)
        (cons (format "every sequence of one or two tokens of ~a kinds" (length kinds))
              (append (sequences kinds 1) (sequences kinds 2)))
        (cons (format "every sequence of three tokens of ~a kinds" (length told-apart))
              (sequences told-apart 3))))

;; ---- for the tokenizer ---------------------------------------------------------------------------------
;; alphabet : one character of each kind the token rules tell apart
;;   a  a letter (a hexadecimal digit too)      _  a word character that is no hexadecimal digit
;;   T Z L u  the letters that stand in a time, a zone, a Long, a \u escape
;;   0  a digit                                  space, tab, \r, \n  white space, each counted its way
;;   ' ` \  the quotes and the escape            @ . - + : the marks a date or a number is written with
;;   / *  the marks a comment is written with    $  begins $this    ! = ~ <  the marks that pair
;;   (  a mark that stands alone                 "  no token, with its own message    é  no token
(define alphabet
  (string->list "a_TZLu0 \t\r\n'`\\@.-+:/*$!=~<(\"é"))
(define (strings-up-to n)
  (for*/list ([k (in-range 1 (add1 n))] [a (in-list (arrangements alphabet k))]) (list->string a)))
(define short-strings (strings-up-to 4))

;; pieces of tokens, run together
(define lexical-pieces
  '("@" "@T" "2014" "-01" "-25" "T" "12" ":30" ":00" ".5" ".559" "Z" "+01:00" "-05:00" "+0" "1" "42" "L" "1.5" "."
    "'" "\\'" "\\\\" "\\u0041" "\\uD800" "\\uD83D\\uDD25" "\\u12" "\\n" "\\q" "`" "\\`" "a b" "\n" "\r\n" "\r" "\t" " "
    "true" "false" "truex" "days" "day" "year" "years_" "and" "or" "is" "as" "in" "sort" "asc" "desc" "div" "mod"
    "implies" "xor" "contains" "$this" "$index" "$total" "$thi" "$" "%" "%x" "x" "_y" "Patient" "name"
    "<=" ">=" "!=" "!~" "!" "<" ">" "=" "~" "(" ")" "[" "]" "{" "}" "," ";" ":" "|" "&" "+" "-" "*" "/"
    "//" "/*" "*/" "// c" "/* c */" "\"" "\"a\"" "é" "\f" "#" "^" "?" "café" "٣"))
(define lexical-soups
  (for/list ([_ (in-range 20000)])
    (define sep (if (chance 30) " " ""))
    (string-join (for/list ([_ (in-range (add1 (random 8 rng)))]) (pick lexical-pieces)) sep)))

;; texts written for what the tokenizer decides: where a quoted text ends, what an escape is, which
;; characters are letters and space, the marks of an external constant
(define written-texts
  '("'a\\'" "'a\\'b" "'a\\'b\\'c" "'a\\\\'" "'a\\\\\\'" "x = 'it\\'s" "`a\\`" "`a\\`b" "'C:\\users'" "'\\u'" "'\\u12'" "'\\u0041\\u00e9'"
    "'\\uD800'" "'a\\uDFFFb' + 1" "`\\uD83D\\uDD25`" "'\\q\\.\\/'" "'line\nbreak'" "'tab\there'" "`a\r\nb`.c"
    "% x" "%\n`us-zip`" "% /* c */ 'a b'" "%'a\\'b'" "%" "% %" "%5" "%div" "%true" "%year" "%sort" "%`a\\`b`" "%`a\\nb`"
    "caf\u00e9" "'caf\u00e9'" "a\fb" "a\u00a0b" "\u0663 + 1" "x\u0663" "1\u0663" "@2014-01-25T14:30:00.559+01:00" "@2014-01-25T14:30:00.+01:00"
    "@T14:30:00Z" "@2014T14Z" "@2014-01-25T" "@2014-01-25T14:30:00.5-0" "1.5L" "12L3" "1.e" "1..2" "5.days" "5 days.x"
    "a // c\r\nb" "a /* c\r\n */ b" "a /* open" "/**/a" "/*/ a" "$thisx" "$this.$index.$total" "a<=b>=c!=d!~e" "a!b" "a\t\tb\r\nc"))

;; lexical-groups : the texts the tokenizer's tests ask about: the parser's, and these
(define lexical-groups
  (append parser-groups
          (list (cons "written for the tokenizer" written-texts)
                (cons (format "every string of up to four of ~a characters" (length alphabet)) short-strings)
                (cons "pieces of tokens run together" lexical-soups))))
