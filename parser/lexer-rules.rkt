#lang racket/base

;;; lexer-rules.rkt — the TOKEN RULES of FHIRPath, as a lexer generated from them (br-parser-tools).
;;;
;;; This is not what runs: parser/lexer.rkt is the tokenizer in use, written by hand, and
;;; tests/lexer-test.rkt holds it to this module — the same tokens (type, value, line, column,
;;; position, span) or the same lex error, word for word, at the same place. This module publishes
;;; what a token is, rule by rule, as the brag grammar (grammar.rkt) publishes the grammar; like it,
;;; it is loaded by the tests alone.
;;;
;;; The rules follow the lexical rules of HL7's fhirpath.g4 (tests/vendor), which
;;; tests/antlr-test.rkt asks of ANTLR's own lexer:
;;;   - letters and digits are ASCII's ([A-Za-z_][A-Za-z0-9_]*, [0-9]+), white space is space, tab,
;;;     carriage return and line feed, a `//` comment ends before a line's end;
;;;   - a word the g4 writes as a literal is a token of its own, its text its type: the operators
;;;     that are words (`and` `or` `xor` `implies` `in` `contains` `is` `as` `div` `mod`), `sort`
;;;     `asc` `desc`, the calendar words of a quantity's unit (`year` … `milliseconds`), `$this`
;;;     `$index` `$total`, and the marks, `%` among them (an external constant is the PARSER's:
;;;     `%` and a name or a string, white space allowed between);
;;;   - a string or a delimited identifier is the g4's `'(ESC | .)*? '`: it ends at the first quote
;;;     no backslash escapes — and, as ANTLR reads that rule, when there is no such quote in the
;;;     rest of the text, at the LAST escaped one (`'a\'` is the string `a\`).
;;; Beyond the g4: `;` is a token (this parser's program form: expressions separated by `;`).
;;;
;;; Named tokens (NUMBER, LONG, STRING, BOOL, IDENTIFIER, DATE, DATETIME, TIME) carry a value;
;;; operators/keywords are emitted with their literal string as the token TYPE so the grammar's
;;; "and"/"."/"<=" literals match. NUMBER keeps its lexeme (decimal precision). Temporal literals
;;; are tagged (date-lit/datetime-lit/time-lit) at lex time so they survive as data. WS + // and
;;; /* */ comments are skipped tokens.

(require brag/support
         br-parser-tools/lex
         (only-in fhir/diagnostic diagnostic loc raise-diagnostic exn:fail:diagnostic?)
         (prefix-in : br-parser-tools/lex-sre)
         racket/contract
         (only-in "ast.rkt" date-lit datetime-lit time-lit long-lit))

(provide (contract-out [tokenize (-> input-port? any/c)]))

(define (trim-ends s) (substring s 1 (sub1 (string-length s))))

;; unescape FHIRPath string escapes, incl. \uXXXX (two of them that are the halves of a surrogate
;; pair are the one character they name; a half alone names none: integer->char raises, and the
;; text is no token); a backslash before any other character is dropped (`\.` is `.`, and a `\u`
;; that four hexadecimal digits do not follow is `u`)
(define (unescape s)
  (regexp-replace* #px"\\\\(u[dD][89abAB][0-9a-fA-F]{2}\\\\u[dD][c-fC-F][0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|.)" s
    (lambda (_ g)
      (cond
        [(= (string-length g) 11)
         (string (integer->char (+ #x10000
                                   (* #x400 (- (string->number (substring g 1 5) 16) #xD800))
                                   (- (string->number (substring g 7 11) 16) #xDC00))))]
        [(= (string-length g) 5) (string (integer->char (string->number (substring g 1) 16)))]
        [else (case g
                [("n") "\n"] [("t") "\t"] [("r") "\r"] [("f") "\f"]
                [("\\") "\\"] [("'") "'"] [("\"") "\""] [("`") "`"] [("/") "/"]
                [else g])]))))

(define-lex-abbrevs
  [digit (char-range "0" "9")]
  [letter (:or (char-range "a" "z") (char-range "A" "Z"))]
  [tz (:or "Z" (:: (:or "+" "-") digit digit ":" digit digit))]
  [timeformat (:: digit digit
                  (:? (:: ":" digit digit
                          (:? (:: ":" digit digit (:? (:: "." (:+ digit))))))))]
  [dateformat (:: digit digit digit digit
                  (:? (:: "-" digit digit (:? (:: "-" digit digit)))))])

(define fhirpath-lexer
  (lexer-srcloc
   [(eof) (void)]
   [(:or " " "\t" "\r" "\n") (token 'WS lexeme #:skip? #t)]
   [(:: "//" (:* (:~ "\n" "\r"))) (token 'COMMENT lexeme #:skip? #t)]
   [(:: "/*" (:* (:or (:~ "*") (:: "*" (:~ "/")))) (:* "*") "*/") (token 'COMMENT lexeme #:skip? #t)]

   ;; string literal (single-quoted). The optional backslash before the closing quote is the g4's
   ;; `(ESC | .)*?` as ANTLR reads it: a string that no unescaped quote ends, ends at its last
   ;; escaped one (the longest match is the unescaped quote whenever there is one)
   [(:: "'" (:* (:or (:: "\\" any-char) (:~ "'" "\\"))) (:? "\\") "'")
    (token 'STRING (unescape (trim-ends lexeme)))]

   ;; temporal literals — precise so a trailing "." stays a navigation dot
   [(:: "@" "T" timeformat) (token 'TIME (time-lit (substring lexeme 2)))]
   [(:: "@" dateformat "T" (:? (:: timeformat (:? tz)))) (token 'DATETIME (datetime-lit (substring lexeme 1)))]
   [(:: "@" dateformat) (token 'DATE (date-lit (substring lexeme 1)))]

   ;; number (integer or decimal) — keep the lexeme for precision; a Long (3.0.0) ends in L
   [(:: (:+ digit) (:? (:: "." (:+ digit)))) (token 'NUMBER lexeme)]
   [(:: (:+ digit) "L") (token 'LONG (long-lit (substring lexeme 0 (sub1 (string-length lexeme)))))]

   ;; boolean before identifiers
   [(:or "true" "false") (token 'BOOL (string=? lexeme "true"))]

   ;; keyword operators / special vars before identifiers
   [(:or "implies" "and" "or" "xor" "in" "contains" "is" "as" "div" "mod") (token lexeme lexeme)]
   ;; 3.0.0's keywords of sort() (`sort(family desc)`); each is also a name (grammar.rkt)
   [(:or "sort" "asc" "desc") (token lexeme lexeme)]
   ;; the calendar words of a quantity's unit (the g4's dateTimePrecision and its plural); each is
   ;; also a name here (grammar.rkt)
   [(:or "year" "month" "week" "day" "hour" "minute" "second" "millisecond"
         "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds")
    (token lexeme lexeme)]
   [(:or "$this" "$index" "$total") (token lexeme lexeme)]

   ;; identifiers (plain and backtick-delimited)
   [(:: (:or letter "_") (:* (:or letter digit "_"))) (token 'IDENTIFIER (string->symbol lexeme))]
   [(:: "`" (:* (:or (:: "\\" any-char) (:~ "`" "\\"))) (:? "\\") "`")
    (token 'IDENTIFIER (string->symbol (unescape (trim-ends lexeme))))]

   ;; multi-char operators before single-char
   [(:or "<=" ">=" "!=" "!~") (token lexeme lexeme)]
   [(:or "." "[" "]" "(" ")" "," ";" "{" "}" ":" "|" "&" "+" "-" "*" "/" "=" "<" ">" "~" "%")
    (token lexeme lexeme)]

   ;; text no rule above reads: one character, so it loses to every rule that reads one or more
   ;; (a tie goes to the earlier rule). The token carries the text from that character to the next
   ;; space, so the error quotes what was written there (`@@`, `"a"`) — reading it after the lexer
   ;; had failed quoted what FOLLOWED the failure (nothing for `@@`, `a"` for `"a"`).
   [any-char (token 'UNRECOGNIZED (string-append lexeme (rest-of-word input-port)))]))

;; rest-of-word : input-port -> String   the characters up to the next space, without reading them
(define (rest-of-word ip)
  (define s (peek-string 40 0 ip))
  (if (eof-object? s) "" (car (regexp-split #rx"[ \t\r\n]" s))))

;; unrecognized-message : String -> String   what to say of text no token reads
(define (unrecognized-message text)
  (format "unrecognized text `~a`~a" text
          (if (regexp-match? #rx"^\"" text) " (a string is written in single quotes: 'text')" "")))

;; positioned : lexer-srcloc result -> token   the token with its line/column/position/span, so brag
;; reports parse errors there (token accessors downstream are unchanged); unmatched text is a
;; positioned LEX diagnostic (fhir/diagnostic) at the character where it starts
(define (positioned t)
  (cond [(srcloc-token? t)
         (define tok (srcloc-token-token t))
         (define sl (srcloc-token-srcloc t))
         (when (and (token-struct? tok) (eq? (token-struct-type tok) 'UNRECOGNIZED))
           (raise-diagnostic (diagnostic 'fhirpath 'lex 'error (unrecognized-message (token-struct-val tok))
                                         (loc #f (srcloc-line sl) (let ([c (srcloc-column sl)]) (and c (add1 c)))
                                              (srcloc-position sl) (string-length (token-struct-val tok))))))
         (if (token-struct? tok)
             (token (token-struct-type tok) (token-struct-val tok)
                    #:line (srcloc-line sl) #:column (srcloc-column sl)
                    #:position (srcloc-position sl) #:span (srcloc-span sl)
                    #:skip? (token-struct-skip? tok))
             tok)]
        [else t]))
(define ((positioned-lexer lang lex) ip)
  (define-values (line col pos) (port-next-location ip))
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:diagnostic? e))))
                   (lambda (e)
                     (define rest (let ([s (peek-string 30 0 ip)]) (if (eof-object? s) "" s)))
                     (raise-diagnostic (diagnostic lang 'lex 'error
                                                   (format "unrecognized text `~a`" (car (regexp-split #rx"[ \t\r\n]" rest)))
                                                   (loc #f line (and col (add1 col)) pos #f))))])
    (positioned (lex ip))))

(define (tokenize ip)
  (port-count-lines! ip)
  (define next (positioned-lexer 'fhirpath fhirpath-lexer))
  (lambda () (next ip)))
