#lang racket/base

;;; parse.rkt — the FHIRPath parse API: string -> AST.
;;;
;;; Shared by the library and the (future) #lang reader. A text is read by the parser
;;; (descent.rkt: recursive descent, written by hand) straight to the compact prefab AST; a text
;;; that is no FHIRPath is refused at a token, and the diagnostic is made from that token here.
;;; The brag grammar (grammar.rkt, from the published fhirpath.g4) publishes what the parser reads;
;;; it is loaded by the tests alone (the `grammar` submodule below is its side of
;;; tests/descent-test.rkt, which holds the two to one answer).
;;; A parse failure raises exn:fail:diagnostic (the harness maps it to a `syntax` invalid-test
;;; outcome).

(require racket/contract
         (only-in brag/support srcloc-token? srcloc-token-token token-struct-type token-struct-val token-struct? token-struct-skip? token-struct-offset
                  token-struct-line token-struct-column token-struct-span)
         (only-in fhir/diagnostic raise-diagnostic refusal-diagnostic diagnostic loc)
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
                                (separator-loc (lex str))))))))

;; lex : string -> (listof token)   every token of the text, skipped ones (space, comments) included
(define (lex str) (collect (tokenize (open-input-string str))))

;; separator-loc : (listof token) -> loc|#f   where the first `;` stands (the grammar has `;` between
;; the expressions of a program only; one inside a string is part of a STRING token)
(define (separator-loc toks)
  (for/first ([t (in-list toks)]
              #:when (let ([k (probe-token t)]) (and k (equal? (format "~a" (token-struct-type k)) ";"))))
    (define k (probe-token t))
    (loc #f (token-struct-line k) (let ([c (token-struct-column k)]) (and c (add1 c)))
         (token-struct-offset k) (token-struct-span k))))

;; a syntax error raises exn:fail:diagnostic (fhir/diagnostic): positioned, "the expression ends
;; after `x`" when the input runs out; a text with no token at all (nothing, space, a comment) is
;; "the expression is empty" (brag's own words for it were "unexpected no-tokens `#f`")
;; parse-fhirpath-program : String -> (listof AST)   the `;`-separated expressions of a text
(define (parse-fhirpath-program str)
  (define toks (lex str))
  (define real (real-tokens toks))
  (when (null? real)
    (raise-diagnostic (diagnostic 'fhirpath 'parse 'error "the expression is empty" #f)))
  (define answer (descend-program real))
  (when (refused? answer) (raise-diagnostic (refusal str real answer)))
  (check-bare-units! toks)
  answer)

;; refusal : String (listof Token) Refused -> diagnostic   "unexpected `)`" at the token that cannot
;; stand where it does; "the expression ends after `(`", at the last token, when the text ends too
;; soon. A literal that is no text (a date, a Long) is quoted as the text writes it.
(define (refusal str real r)
  (define end? (= (refused-at r) (length real)))
  (define t (list-ref real (if end? (sub1 (length real)) (refused-at r))))
  (define value (token-struct-val t))
  (define start (token-struct-offset t))
  (define written
    (if (and (not (string? value)) (not (symbol? value)) start (token-struct-span t))
        (substring str (sub1 start) (+ (sub1 start) (token-struct-span t)))
        value))
  (refusal-diagnostic 'fhirpath (token-struct-type t) written
                      (loc #f (token-struct-line t) (let ([c (token-struct-column t)]) (and c (add1 c)))
                           (token-struct-offset t) (token-struct-span t))
                      #:end? end? #:unit "expression"))

;; real-tokens : (listof token) -> (listof token-struct)   the tokens the parser reads (space and
;; comments left out)
(define (real-tokens toks) (filter values (map probe-token toks)))

;; check-bare-units! : (listof token) -> Void
;; a quantity's unit is a calendar duration word written bare (`5 days`) or a UCUM unit written as a
;; string (`5 'mg'`): the grammar's `unit` is dateTimePrecision | pluralDateTimePrecision | STRING.
;; `5 mg` was read as `5 'mg'`; it is a parse error at the word. A NUMBER followed by an IDENTIFIER
;; is always a quantity (`as`, `is`, `div`, … are tokens of their own), so the tokens decide it.
(define (check-bare-units! toks)
  (let loop ([ks (filter values (map probe-token toks))])
    (when (and (pair? ks) (pair? (cdr ks)))
      (define num (car ks)) (define unit (cadr ks))
      (when (and (eq? (token-struct-type num) 'NUMBER) (eq? (token-struct-type unit) 'IDENTIFIER)
                 (not (calendar-word? (symbol->string (token-struct-val unit)))))
        (define word (symbol->string (token-struct-val unit)))
        (raise-diagnostic
         (diagnostic 'fhirpath 'parse 'error
                     (format "`~a` is no calendar duration (year … millisecond, or a plural): a UCUM unit is quoted, ~a '~a'"
                             word (token-struct-val num) word)
                     (loc #f (token-struct-line unit) (let ([c (token-struct-column unit)]) (and c (add1 c)))
                          (token-struct-offset unit) (token-struct-span unit)))))
      (loop (cdr ks)))))
;; probe-token : token|srcloc-token -> token-struct|#f   (skip tokens excluded)
(define (probe-token t)
  (define k (if (srcloc-token? t) (srcloc-token-token t) t))
  (and (token-struct? k) (not (token-struct-skip? k)) k))
(define (collect next) (let loop ([acc '()]) (define t (next)) (if (void? t) (reverse acc) (loop (cons t acc)))))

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
  ;; real-tokens-of : string -> (listof token-struct)   the tokens of a text, as the parser is given them
  (define (real-tokens-of str) (real-tokens (lex str)))
  (define (token-thunk ts) (lambda () (if (null? ts) (void) (begin0 (car ts) (set! ts (cdr ts))))))
  ;; brag-program : (listof token-struct) -> (listof AST)   brag's tree, lowered; raises when the
  ;; grammar does not read the tokens
  (define (brag-program real) (lower-program (g:parse-to-datum (token-thunk real))))
  ;; error-at : (listof token-struct) -> an offset | #f   where brag's parser stops; #f when it reads them
  (define (error-at real)
    (with-handlers ([exn:fail? error-position])
      (g:parse-to-datum (token-thunk real))
      #f))
  ;; brag-refused-at : (listof token-struct) (listof token-struct) -> index | #f   the index of the
  ;; token the published grammar cannot take, the number of tokens when they run out, #f when it
  ;; reads them. brag names the last token both when it cannot stand and when more is needed after
  ;; it; more is needed exactly when SOME token put after the last moves the error past it or makes
  ;; an expression (`kinds`: one token of each kind to try).
  (define (brag-refused-at real kinds)
    (define at (error-at real))
    (define last-pos (and (pair? real) (token-struct-offset (car (reverse real)))))
    (cond
      [(not at) #f]
      [(< at last-pos) (for/first ([t (in-list real)] [k (in-naturals)] #:when (= (token-struct-offset t) at)) k)]
      [(for/or ([kind (in-list kinds)])
         (define after (error-at (append real (list (token (token-struct-type kind) (token-struct-val kind)
                                                           #:position (+ last-pos 100000) #:line 1 #:column 0)))))
         (or (not after) (> after last-pos)))
       (length real)]
      [else (sub1 (length real))])))

