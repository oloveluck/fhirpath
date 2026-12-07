#lang racket/base

;;; parse.rkt — the FHIRPath parse API: string -> AST.
;;;
;;; Shared by the library and the (future) #lang reader. A text is cut into tokens by the
;;; tokenizer (lexer.rkt) and read by the parser (descent.rkt: recursive descent) straight to the
;;; compact prefab AST — both written by hand; a text that is no FHIRPath is refused at a token,
;;; and the diagnostic is made from that token here.
;;; What they read is PUBLISHED three ways, none of which runs: the token rules (lexer-rules.rkt, a
;;; generated lexer), the brag grammar (grammar.rkt) and HL7's own fhirpath.g4 (tests/vendor). The
;;; tests hold each to the code in use: tests/lexer-test.rkt, tests/descent-test.rkt (the `grammar`
;;; submodule below is its side) and tests/antlr-test.rkt (ANTLR itself, asked of the g4).
;;; A parse failure raises exn:fail:diagnostic (the harness maps it to a `syntax` invalid-test
;;; outcome).

(require racket/contract
         (only-in fhir/diagnostic raise-diagnostic refusal-diagnostic diagnostic loc)
         "token.rkt"
         "lexer.rkt"
         "ast.rkt"
         "descent.rkt")

(provide
 (contract-out
  [parse-fhirpath         (-> string? any/c)]     ; one expression -> AST
  [parse-fhirpath-program (-> string? list?)]))    ; ;-separated program -> (listof AST)

;; Memoized: the same expressions (invariants, search params, navigation) are parsed thousands of times
;; by the validator and capability search. ASTs are immutable prefab values, so sharing is safe.
;; FHIRPath is ONE expression: several separated by `;` are a parse error at the first `;`.
(define parse-cache (make-hash))
(define (parse-fhirpath str)
  (hash-ref! parse-cache str
             (lambda ()
               (define program (parse-fhirpath-program str))
               (if (null? (cdr program))
                   (car program)
                   (raise-diagnostic
                    (diagnostic 'fhirpath 'parse 'error
                                (format "unexpected `;`: one expression is expected, this is ~a" (length program))
                                (separator-loc (tokenize str))))))))

;; token-loc : Token -> loc   where a token stands
(define (token-loc t)
  (loc #f (tok-line t) (let ([c (tok-column t)]) (and c (add1 c)))
       (tok-offset t) (tok-span t)))

;; separator-loc : (listof Token) -> loc|#f   where the first `;` stands (the grammar has `;` between
;; the expressions of a program only; one inside a string is part of a STRING token)
(define (separator-loc toks)
  (for/first ([t (in-list toks)] #:when (eq? (tok-type t) '|;|)) (token-loc t)))

;; a syntax error raises exn:fail:diagnostic (fhir/diagnostic): positioned, "the expression ends
;; after `x`" when the input runs out; a text with no token at all (nothing, space, a comment) is
;; "the expression is empty" (brag's own words for it were "unexpected no-tokens `#f`")
;; parse-fhirpath-program : String -> (listof AST)   the `;`-separated expressions of a text
(define (parse-fhirpath-program str)
  (define real (tokenize str))
  (when (null? real)
    (raise-diagnostic (diagnostic 'fhirpath 'parse 'error "the expression is empty" #f)))
  (define answer (descend-program real))
  (when (refused? answer) (raise-diagnostic (refusal real answer)))
  answer)

;; refusal : (listof Token) Refused -> diagnostic   "unexpected `)`" at the token that cannot
;; stand where it does; "the expression ends after `(`", at the last token, when the text ends too
;; soon. A literal that is no text (a date, a Long) is quoted as the text writes it. A word
;; straight after a number is a unit that is none (below).
(define (refusal real r)
  (define end? (= (refused-at r) (length real)))
  (define at (if end? (sub1 (length real)) (refused-at r)))
  (define t (list-ref real at))
  (or (and (not end?) (> at 0) (bare-unit (list-ref real (sub1 at)) t))
      (refusal-diagnostic 'fhirpath (tok-type t) (written t) (token-loc t)
                          #:end? end? #:unit "expression")))

;; written : Token -> String|Symbol   the token as the text writes it
(define (written t)
  (define v (tok-val t))
  (cond [(or (string? v) (symbol? v)) v]
        [(boolean? v) (if v "true" "false")]
        [(date-lit? v) (string-append "@" (date-lit-str v))]
        [(datetime-lit? v) (string-append "@" (datetime-lit-str v))]
        [(time-lit? v) (string-append "@T" (time-lit-str v))]
        [(long-lit? v) (string-append (long-lit-digits v) "L")]
        [else v]))

;; bare-unit : Token Token -> diagnostic | #f
;; a quantity's unit is a calendar duration word written bare (`5 days`) or a UCUM unit written as a
;; string (`5 'mg'`): the grammar's `unit` is dateTimePrecision | pluralDateTimePrecision | STRING.
;; A word after a number can be nothing else, so the parser refuses `5 mg` at the word; said here as
;; what it is. (A calendar word in backticks is a name, not the word: the plain refusal.)
(define (bare-unit number unit)
  (and (eq? (tok-type number) 'NUMBER) (eq? (tok-type unit) 'IDENTIFIER)
       (let ([word (symbol->string (tok-val unit))])
         (and (not (calendar-word? word))
              (diagnostic 'fhirpath 'parse 'error
                          (format "`~a` is no calendar duration (year … millisecond, or a plural): a UCUM unit is quoted, ~a '~a'"
                                  word (tok-val number) word)
                          (token-loc unit))))))

(module+ test
  (require fhir/diagnostic)
  (require rackunit)
  ;; path navigation lowers to nested invokes
  (check-equal? (parse-fhirpath "Patient.name.given")
                (fp-invoke (fp-invoke (fp-invoke #f 'Patient) 'name) 'given))
  ;; precedence: a or b and c  =>  a or (b and c)
  (check-equal? (parse-fhirpath "a or b and c")
                (fp-binop 'or (fp-invoke #f 'a)
                          (fp-binop 'and (fp-invoke #f 'b) (fp-invoke #f 'c))))
  ;; function call with args, unevaluated later
  (check-equal? (parse-fhirpath "name.where(use = 'official')")
                (fp-call (fp-invoke #f 'name) 'where
                         (list (fp-binop '= (fp-invoke #f 'use) (fp-lit "official")))))
  ;; indexer
  (check-equal? (parse-fhirpath "name[0]") (fp-index (fp-invoke #f 'name) (fp-lit 0)))
  ;; type ops + qualified type
  (check-equal? (parse-fhirpath "value is Quantity")
                (fp-typeop 'is (fp-invoke #f 'value) 'Quantity))
  (check-equal? (parse-fhirpath "x is System.Decimal")
                (fp-typeop 'is (fp-invoke #f 'x) 'System.Decimal))
  ;; literals: integer, decimal (precision), string, boolean, empty
  (check-equal? (parse-fhirpath "1") (fp-lit 1))
  (check-equal? (parse-fhirpath "1.50") (fp-lit (dec-lit "1.50")))
  (check-equal? (parse-fhirpath "{}") (fp-lit 'empty))
  (check-equal? (parse-fhirpath "true") (fp-lit #t))
  ;; quantities: calendar keyword + UCUM string
  (check-equal? (parse-fhirpath "1 year") (fp-lit (qty-lit 1 "year")))
  (check-equal? (parse-fhirpath "4 'mg'") (fp-lit (qty-lit 4 "mg")))
  ;; temporal literals keep their lexeme; a trailing dot is navigation
  (check-equal? (parse-fhirpath "@2014-01-25") (fp-lit (date-lit "2014-01-25")))
  (check-equal? (parse-fhirpath "@2014-01-25T14:30:00Z") (fp-lit (datetime-lit "2014-01-25T14:30:00Z")))
  (check-equal? (parse-fhirpath "@T12:00") (fp-lit (time-lit "12:00")))
  (check-equal? (parse-fhirpath "@2014.toString()")
                (fp-call (fp-lit (date-lit "2014")) 'toString '()))
  ;; keyword as member name
  (check-equal? (parse-fhirpath "Patient.contains") (fp-invoke (fp-invoke #f 'Patient) 'contains))
  ;; externals + special vars
  (check-equal? (parse-fhirpath "%context") (fp-extern "context"))
  (check-equal? (parse-fhirpath "$this") (fp-var '$this))
  ;; unary minus
  (check-equal? (parse-fhirpath "-3") (fp-unop '- (fp-lit 3)))
  ;; diagnostics
  (define (diag s) (with-handlers ([exn:fail:diagnostic? (lambda (e) (diagnostic->string (exn:fail:diagnostic-diagnostic e)))]) (parse-fhirpath s) #f))
  (check-equal? (diag "Patient.name.where(") "<input>:1:19: fhirpath parse error: the expression ends after `(`")
  (check-equal? (diag "Patient.name.where(use = )") "<input>:1:26: fhirpath parse error: unexpected `)`")
  ;; a literal is quoted as written; a number's unit is never a word that is an operator
  (check-equal? (diag "a 7L") "<input>:1:3: fhirpath parse error: unexpected long `7L`")
  (check-equal? (diag "a @2014-01") "<input>:1:3: fhirpath parse error: unexpected date `@2014-01`")
  (check-equal? (diag "( ( a )") "<input>:1:7: fhirpath parse error: the expression ends after `)`")
  (check-equal? (diag "5 is") "<input>:1:3: fhirpath parse error: the expression ends after `is`")
  (check-equal? (diag "5 desc") "<input>:1:3: fhirpath parse error: unexpected `desc`")
  (check-equal? (diag "Patient.name ## x") "<input>:1:14: fhirpath lex error: unrecognized text `##`")
  ;; the text quoted is where the lexer stopped, not what followed it (`@@` quoted nothing)
  (check-equal? (diag "@@") "<input>:1:1: fhirpath lex error: unrecognized text `@@`")
  (check-equal? (diag "a = @x") "<input>:1:5: fhirpath lex error: unrecognized text `@x`")
  (check-equal? (diag "code.contains(\":\")") "<input>:1:15: fhirpath lex error: unrecognized text `\":\")` (a string is written in single quotes: 'text')")
  ;; one expression: a second one after `;` is a parse error at the `;` (it was a plain exn:fail, a
  ;; stack trace at the command line); a `;` inside a string is text
  (check-equal? (diag "1 = 1; 2") "<input>:1:6: fhirpath parse error: unexpected `;`: one expression is expected, this is 2")
  (check-equal? (diag "name;\n given; 3") "<input>:1:5: fhirpath parse error: unexpected `;`: one expression is expected, this is 3")
  (check-equal? (parse-fhirpath "'a; b'") (fp-lit "a; b"))
  (check-equal? (diag "1 = 1;") "<input>:1:6: fhirpath parse error: the expression ends after `;`")
  ;; no expression at all (it was "unexpected no-tokens `#f`")
  (check-equal? (diag "") "fhirpath parse error: the expression is empty")
  (check-equal? (diag "  \n") "fhirpath parse error: the expression is empty")
  (check-equal? (diag "// only a comment") "fhirpath parse error: the expression is empty")
  ;; a bare unit is a calendar word; a UCUM unit is quoted (`5 mg` was read as 5 'mg')
  (check-equal? (diag "value > 5 mg") "<input>:1:11: fhirpath parse error: `mg` is no calendar duration (year … millisecond, or a plural): a UCUM unit is quoted, 5 'mg'")
  (check-equal? (diag "1.5 kg") "<input>:1:5: fhirpath parse error: `kg` is no calendar duration (year … millisecond, or a plural): a UCUM unit is quoted, 1.5 'kg'")
  (check-equal? (parse-fhirpath "5 days") (fp-lit (qty-lit 5 "days")))
  (check-equal? (parse-fhirpath "5 'days'") (fp-lit (qty-lit 5 "days")))
  (check-equal? (parse-fhirpath "5 div 2") (fp-binop 'div (fp-lit 5) (fp-lit 2))))

;; The published grammar's side, for tests/descent-test.rkt (which holds the parser to it): what
;; the parser brag builds from grammar.rkt says of the same text.
(module+ grammar
  (require (prefix-in g: "grammar.rkt")
           (only-in brag/support token)
           (only-in fhir/diagnostic error-position))
  (provide brag-program brag-refused-at real-tokens-of)
  ;; real-tokens-of : string -> (listof Token)   the tokens of a text, as the parser is given them
  (define (real-tokens-of str) (tokenize str))
  ;; token-thunk : (listof Token) -> (-> brag-token | void)   the tokens as brag's parser takes them
  (define (token-thunk ts)
    (lambda ()
      (cond [(null? ts) (void)]
            [else (define t (car ts))
                  (set! ts (cdr ts))
                  (token (tok-type t) (tok-val t) #:position (tok-offset t) #:line (tok-line t)
                         #:column (tok-column t) #:span (tok-span t))])))
  ;; brag-program : (listof Token) -> (listof AST)   brag's tree, lowered; raises when the
  ;; grammar does not read the tokens
  (define (brag-program real) (lower-program (g:parse-to-datum (token-thunk real))))
  ;; error-at : (listof Token) -> an offset | #f   where brag's parser stops; #f when it reads them
  (define (error-at real)
    (with-handlers ([exn:fail? error-position])
      (g:parse-to-datum (token-thunk real))
      #f))
  ;; brag-refused-at : (listof Token) (listof Token) -> index | #f   the index of the
  ;; token the published grammar cannot take, the number of tokens when they run out, #f when it
  ;; reads them. brag names the last token both when it cannot stand and when more is needed after
  ;; it; more is needed exactly when SOME token put after the last moves the error past it or makes
  ;; an expression (`kinds`: one token of each kind to try).
  (define (brag-refused-at real kinds)
    (define at (error-at real))
    (define last-pos (and (pair? real) (tok-offset (car (reverse real)))))
    (cond
      [(not at) #f]
      [(< at last-pos) (for/first ([t (in-list real)] [k (in-naturals)] #:when (= (tok-offset t) at)) k)]
      [(for/or ([kind (in-list kinds)])
         (define after (error-at (append real (list (tok (tok-type kind) (tok-val kind) (+ last-pos 100000) 1 0 1)))))
         (or (not after) (> after last-pos)))
       (length real)]
      [else (sub1 (length real))])))

