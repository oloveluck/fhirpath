#lang racket/base

;;; antlr-test.rkt — HL7's own grammar (tests/vendor/fhirpath.g4, FHIRPath 3.0.0's, as published)
;;; given to ANTLR itself, and the lexer and parser ANTLR makes of it held to the tokenizer and
;;; the parser in use (parser/lexer.rkt, parser/descent.rkt, written by hand).
;;;
;;; Run where the environment variable FHIRPATH_ANTLR names ANTLR 4's complete jar
;;; (antlr-4.13.2-complete.jar) and `java` and `javac` are on the PATH; otherwise it says so and
;;; checks nothing. The grammar file is given to the tool as it is vendored: nothing is added to
;;; it (its start rule, `entireExpression`, ends in EOF already). It asks:
;;;
;;;   the tool reads the grammar with no error and no warning;
;;;   ANTLR's lexer cuts every text of the corpus into the tokens the tokenizer in use makes —
;;;     the same kinds at the same characters — and where a text holds something that is no
;;;     token, both stop at the same character;
;;;   ANTLR's parser reads a text exactly when the parser in use does; where both read it, they
;;;     nest it the same way (ANTLR's tree, turned into this package's AST rule by rule, IS the
;;;     AST the parser gives); where both refuse it, it is at the same token.
;;;
;;; Where the two differ on purpose, the difference is a CLASS here, named, with the count of the
;;; texts in it; a text that differs under no class fails the test. The classes:
;;;
;;;   `;`               this parser's program form (expressions separated by `;`): a token here,
;;;                     no token of the g4's (parse-fhirpath, which reads ONE expression, refuses
;;;                     a second one at the `;`)
;;;   calendar names    `year` … `milliseconds` are words of a quantity's unit only in the g4 (its
;;;                     `identifier` does not list them); here each is a name too
;;;                     (`Patient.day`, `%year`, `x is day`)
;;;   surrogate escape  a string whose `\uXXXX` names half of a surrogate pair is a token of the
;;;                     g4's; a string of this implementation cannot hold that character, and the
;;;                     tokenizer refuses the text
;;;
;;; A class could hide a difference of another kind in the same text. So the texts of the first
;;; two classes are asked a second time, of a copy of the grammar with exactly those two
;;; departures written into it (`with-departures`, made in a temporary directory; the vendored
;;; file is never changed): `(';' expression)*` before EOF in the start rule, and the two rules of
;;; calendar words added to `identifier`. Of that grammar ANTLR's parser and the one in use must
;;; say the same of every one of them, with no class left.
;;;
;;; The texts are tests/corpus.rkt's: everything the parser's own test asks about, every string of
;;; up to three characters of the tokenizer's alphabet, one in twelve of those of four, and pieces
;;; of tokens run together.
;;;
;;; tests/antlr/Check.java only runs the generated lexer and parser and prints; the comparing is here.

(require rackunit racket/list racket/string racket/file racket/port racket/system racket/match racket/runtime-path
         (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic-loc loc-position loc-span)
         "../parser/ast.rkt" "../parser/token.rkt" "../parser/lexer.rkt"
         (only-in "../parser/descent.rkt" descend-program refused? refused-at)
         (only-in "../parser/parse.rkt" parse-fhirpath-program)
         "corpus.rkt")

(define-runtime-path grammar-file "vendor/fhirpath.g4")
(define-runtime-path bridge "antlr/Check.java")

(define jar (getenv "FHIRPATH_ANTLR"))
(define java (find-executable-path "java"))
(define javac (find-executable-path "javac"))

;; ---- asking ANTLR -----------------------------------------------------------------------------------
;; run : path string … -> (values exit-code said)   a program run with no JVM chatter, its two
;; outputs as one text
(define (run program . args)
  (define out (open-output-string))
  (define code
    (parameterize ([current-output-port out] [current-error-port out]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "JAVA_TOOL_OPTIONS" "")
      (apply system*/exit-code program args)))
  (values code (string-join (filter (lambda (l) (not (regexp-match? #rx"^Picked up " l))) (string-split (get-output-string out) "\n")) "\n")))

;; An Asked is what ANTLR said of one text: (asked lex-error syntax-errors refused-at tree tokens):
;; lex-error the offset of the first text no lexer rule takes, or #f; refused-at the offset of the
;; token its first syntax error is at, 'end, or #f; the tree as Check.java prints it; the tokens
;; as (list type start end), offsets in characters, end one past the last
(struct asked (lex-error syntax-errors refused-at tree tokens))

(define separator "\u001e")
;; with-departures : String -> String   HL7's grammar with this parser's two departures written in:
;; a program is expressions separated by `;`, and a calendar word is an identifier too
(define (with-departures g4)
  (define (replaced text from to)
    (unless (= (length (regexp-match* (regexp-quote from) text)) 1) (error 'with-departures "~s is not once in the grammar" from))
    (string-replace text from to))
  (replaced (replaced g4 ": expression EOF" ": expression (';' expression)* EOF")
            "        | 'sort'\n        ;"
            "        | 'sort'\n        | dateTimePrecision\n        | pluralDateTimePrecision\n        ;"))

;; ask : (Listof String) String -> (Listof Asked)   the lexer and parser ANTLR makes of a grammar
;; (the text of a fhirpath.g4), over the texts
(define (ask texts g4)
  (define work (make-temporary-file "fhirpath-antlr-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (display-to-file g4 (build-path work "fhirpath.g4"))
     (copy-file bridge (build-path work "Check.java"))
     (with-output-to-file (build-path work "texts")
       (lambda () (for ([text (in-list texts)]) (write-string text) (write-string separator))))
     (parameterize ([current-directory work])
       (define-values (tool-code tool-said) (run java "-jar" jar "-Werror" "fhirpath.g4"))
       (test-case "ANTLR reads the grammar with no error and no warning"
         (check-equal? (list tool-code tool-said) (list 0 "")))
       (define-values (javac-code javac-said)
         (apply run javac "-cp" jar "-d" "classes"
                (for/list ([f (in-list (directory-list work))] #:when (regexp-match? #rx"[.]java$" (path->string f))) (path->string f))))
       (check-equal? javac-code 0 javac-said)
       (define code
         (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
           (putenv "JAVA_TOOL_OPTIONS" "")
           (parameterize ([current-error-port (open-output-nowhere)])
             (with-output-to-file "said" (lambda () (system*/exit-code java "-Xss64m" "-cp" (format "~a:classes" jar) "Check" "texts"))))))
       (check-equal? code 0 "the bridge ran")
       (for/list ([line (in-list (file->lines "said"))] #:unless (regexp-match? #rx"^Picked up " line))
         (define m (regexp-match #px"^\\d+ (\\S+) (\\d+) (\\S+) ([^\t]*)\t(.*)$" line))
         (asked (and (not (equal? (cadr m) "-")) (string->number (cadr m)))
                (string->number (caddr m))
                (cond [(equal? (cadddr m) "-") #f] [(equal? (cadddr m) "end") 'end] [else (string->number (cadddr m))])
                (list-ref m 4)
                (for/list ([t (in-list (string-split (list-ref m 5)))])
                  (define parts (regexp-match #px"^(.*):(\\d+):(\\d+)$" t))
                  (list (cadr parts) (string->number (caddr parts)) (add1 (string->number (cadddr parts)))))))))
   (lambda () (delete-directory/files work))))

;; ---- the two tokenizers in one form --------------------------------------------------------------------
;; A Cut is (list kind start end): a token's kind as this package names it (a named token's
;; symbol, a literal's own text) and the characters it spans
;; antlr-cuts : Asked -> (Listof Cut)   ANTLR's tokens, its hidden ones (space, comments) left out
(define (antlr-cuts a)
  (for/list ([t (in-list (asked-tokens a))] #:unless (member (car t) '("WS" "COMMENT" "LINE_COMMENT")))
    (cons (case (car t)
            [("IDENTIFIER" "DELIMITEDIDENTIFIER") 'IDENTIFIER]
            [("STRING") 'STRING]
            [("INTEGER" "DECIMAL") 'NUMBER]
            [("LONGNUMBER") 'LONG]
            [("DATE") 'DATE] [("DATETIME") 'DATETIME] [("TIME") 'TIME]
            [("true" "false") 'BOOL]
            [else (car t)])
          (cdr t))))

;; index-of-position : String -> (Nat -> Nat)   a token's position (as a port that counts lines
;; says it: `\r\n` one) as an offset into the text
(define (index-of-position text)
  (cond
    [(not (regexp-match? #rx"\r\n" text)) sub1]
    [else
     (define table (make-hash))
     (for/fold ([pos 1]) ([c (in-string text)] [i (in-naturals)])
       (cond [(and (char=? c #\newline) (> i 0) (char=? (string-ref text (sub1 i)) #\return)) pos]
             [else (hash-set! table pos i) (add1 pos)]))
     (lambda (pos) (hash-ref table pos (string-length text)))]))

;; An Ours is (ours tokens cuts error): the tokenizer in use over a text: its tokens and their
;; cuts, or #f and where it stopped — (list offset surrogate?) — when the text holds what is no token
(struct ours (tokens cuts error))
(define (tokenized text)
  (define index (index-of-position text))
  (with-handlers ([exn:fail:diagnostic?
                   (lambda (e)
                     (define at (diagnostic-loc (exn:fail:diagnostic-diagnostic e)))
                     (ours #f #f (list (index (loc-position at)) (not (loc-span at)))))])
    (define tokens (tokenize text))
    (ours tokens
          (for/list ([t (in-list tokens)])
            (list (if (memq (tok-type t) '(NUMBER LONG STRING BOOL IDENTIFIER DATE DATETIME TIME)) (tok-type t) (tok-val t))
                  (index (tok-offset t)) (index (+ (tok-offset t) (tok-span t)))))
          #f)))

;; ---- ANTLR's tree as this package's AST ------------------------------------------------------------------
;; antlr->ast : tree (offset -> Token) -> (listof AST)   (one expression; several of a program)
;; ANTLR's parse tree (Check.java: a rule as (Name child …), named by the alternative's label; a
;; token as the offset it starts at) turned into the AST, rule by rule. A token's value is the
;; one the tokenizer in use gave the token at that offset (the two cut the text the same way, or
;; the text is not compared).
(define (antlr->ast tree token-at)
  (define (val o) (tok-val (token-at o)))
  (define (number o) (let ([v (val o)]) (if (regexp-match? #rx"[.]" v) (dec-lit v) (string->number v))))
  (define (operator o) (let ([v (val o)]) (if (equal? v "|") 'union (string->symbol v))))
  (define (identifier id)
    (match id
      [(list 'Identifier (list (or 'DateTimePrecision 'PluralDateTimePrecision) o)) (string->symbol (val o))] ; with-departures
      [(list 'Identifier o) (let ([v (val o)]) (if (symbol? v) v (string->symbol v)))]))
  (define (qualified q)
    (match q
      [(list 'QualifiedIdentifier parts ...)
       (string->symbol (string-join (for/list ([p (in-list parts)] #:when (pair? p)) (symbol->string (identifier p))) "."))]))
  (define (expr t)
    (match t
      [(list 'TermExpression term) (term-ast term)]
      [(list 'InvocationExpression e _ invocation) (invoke (expr e) invocation)]
      [(list 'IndexerExpression e _ i _) (fp-index (expr e) (expr i))]
      [(list 'PolarityExpression op e) (fp-unop (operator op) (expr e))]
      [(list (or 'MultiplicativeExpression 'AdditiveExpression 'UnionExpression 'InequalityExpression 'EqualityExpression
                 'MembershipExpression 'AndExpression 'OrExpression 'ImpliesExpression)
             l op r)
       (fp-binop (operator op) (expr l) (expr r))]
      [(list 'TypeExpression e op (list 'TypeSpecifier q)) (fp-typeop (operator op) (expr e) (qualified q))]))
  (define (term-ast t)
    (match t
      [(list 'InvocationTerm invocation) (invoke #f invocation)]
      [(list 'LiteralTerm l) (fp-lit (literal l))]
      [(list 'ExternalConstantTerm (list 'ExternalConstant _ x))
       (fp-extern (if (pair? x) (symbol->string (identifier x)) (val x)))]
      [(list 'ParenthesizedTerm _ e _) (expr e)]
      [(list 'InstanceSelectorTerm (list 'InstanceSelector q _ rest ...))
       (fp-new (qualified q)
               (for/list ([el (in-list rest)] #:when (pair? el))
                 (match el [(list 'InstanceElementSelector id _ e) (cons (identifier id) (expr e))])))]))
  (define (invoke target invocation)
    (match invocation
      [(list 'MemberInvocation id) (fp-invoke target (identifier id))]
      [(list (or 'ThisInvocation 'IndexInvocation 'TotalInvocation) o)
       (if target (fp-invoke target (string->symbol (val o))) (fp-var (string->symbol (val o))))]
      ;; the g4's sort rule: `sort` `(` keys `)`, a key an expression and maybe a direction
      [(list 'FunctionInvocation (list 'Function (? number?) _ keys ... _))
       (fp-call target 'sort
                (for/list ([k (in-list keys)] #:when (pair? k))
                  (match k
                    [(list 'SortDirectionArgument e) (expr e)]
                    [(list 'SortDirectionArgument e direction) (if (equal? (val direction) "desc") (fp-desc (expr e)) (expr e))])))]
      [(list 'FunctionInvocation (list 'Function id _ _)) (fp-call target (identifier id) '())]
      [(list 'FunctionInvocation (list 'Function id _ (list 'ParamList args ...) _))
       (fp-call target (identifier id) (for/list ([a (in-list args)] #:when (pair? a)) (expr a)))]))
  (define (literal l)
    (match l
      [(list 'NullLiteral _ _) 'empty]
      [(list 'NumberLiteral o) (number o)]
      [(list (or 'BooleanLiteral 'StringLiteral 'LongNumberLiteral 'DateLiteral 'DateTimeLiteral 'TimeLiteral) o) (val o)]
      [(list 'QuantityLiteral (list 'Quantity o)) (number o)]
      [(list 'QuantityLiteral (list 'Quantity o (list 'Unit u)))
       (qty-lit (number o) (match u [(list (or 'DateTimePrecision 'PluralDateTimePrecision) w) (val w)] [_ (val u)]))]))
  (match tree
    [(list 'EntireExpression parts ... 'EOF) (for/list ([p (in-list parts)] #:when (pair? p)) (expr p))]))

;; ---- one text, both ways ------------------------------------------------------------------------------------
(define calendar-words
  '("year" "month" "week" "day" "hour" "minute" "second" "millisecond"
    "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds"))

;; verdict : String Asked -> Symbol   how the two stand on one text:
;;   'same-stop        something in it is no token, and both stop at the same character
;;   'read             both read it, and nest it the same way
;;   'refused          both refuse it, at the same token
;;   'separator 'calendar-read 'calendar-place 'surrogate   a class of the header
;;   anything else     a difference under no class (the test fails)
(define (verdict text a)
  (define o (tokenized text))
  (define stop (asked-lex-error a))
  (cond
    ;; the tokens
    [(and stop (char=? (string-ref text stop) #\;)) 'separator]
    [(and (ours-error o) (cadr (ours-error o))) 'surrogate]
    [(or stop (ours-error o))
     (if (equal? stop (and (ours-error o) (car (ours-error o)))) 'same-stop 'tokens-stop-elsewhere)]
    [(not (equal? (antlr-cuts a) (ours-cuts o))) 'tokens-differ]
    [(null? (ours-tokens o)) (if (eq? (asked-refused-at a) 'end) 'refused 'empty-text-differs)]
    [else
     ;; the parse
     (define tokens (ours-tokens o))
     (define cuts (ours-cuts o))
     (define answer (descend-program tokens))
     (define place                         ; where the parser in use refuses: an offset, 'end, #f
       (and (refused? answer)
            (if (= (refused-at answer) (length tokens)) 'end (cadr (list-ref cuts (refused-at answer))))))
     (define theirs (asked-refused-at a))  ; where ANTLR's does
     (define (calendar-at? offset)
       (and (number? offset)
            (for/or ([c (in-list cuts)]) (and (= (cadr c) offset) (member (car c) calendar-words) #t))))
     (cond
       [(and (not place) (not theirs))
        (define starts (for/hash ([t (in-list tokens)] [c (in-list cuts)]) (values (cadr c) t)))
        (define tree (read (open-input-string (asked-tree a))))
        (if (equal? (antlr->ast tree (lambda (offset) (hash-ref starts offset))) answer) 'read 'nested-otherwise)]
       [(equal? place theirs) 'refused]
       ;; ANTLR stops at a calendar word where a name stands; here the word is a name, and the
       ;; text is read, or refused further on
       [(and (calendar-at? theirs) (not place)) 'calendar-read]
       [(and (calendar-at? theirs) (or (eq? place 'end) (> place theirs))) 'calendar-place]
       [(not place) 'read-here-only]
       [(not theirs) 'read-by-antlr-only]
       [else 'refused-elsewhere])]))

;; public-outcome : String -> 'read | (list 'refused position) | 'lex   what parse-fhirpath-program
;; does with a text, for holding the parser's own answer (descend-program) to the function programs call
(define (public-agrees? text)
  (define o (tokenized text))
  (define-values (kind position)
    (with-handlers ([exn:fail:diagnostic?
                     (lambda (e)
                       (define at (diagnostic-loc (exn:fail:diagnostic-diagnostic e)))
                       (values 'refused (and at (loc-position at))))])
      (values (parse-fhirpath-program text) #f)))
  (cond
    [(ours-error o) (eq? kind 'refused)]
    [(null? (ours-tokens o)) (and (eq? kind 'refused) (not position))]
    [else
     (define answer (descend-program (ours-tokens o)))
     (cond [(refused? answer)
            (define tokens (ours-tokens o))
            (define t (list-ref tokens (min (refused-at answer) (sub1 (length tokens)))))
            (and (eq? kind 'refused) (equal? position (tok-offset t)))]
           [else (equal? kind answer)])]))

;; ---- the run ---------------------------------------------------------------------------------------------------
(define classes '(separator calendar-read calendar-place surrogate))
(define sames '(same-stop read refused))

(cond
  [(not (and jar (file-exists? jar) java javac))
   (printf "  ANTLR: not asked (set FHIRPATH_ANTLR to antlr-4.13.2-complete.jar, with java and javac on the PATH)\n")]
  [else
   (define groups
     (for/list ([g (in-list lexical-groups)] #:unless (null? (cdr g)))
       (cond
         [(regexp-match? #rx"^every string of up to four" (car g))
          (define-values (short four) (partition (lambda (s) (< (string-length s) 4)) (cdr g)))
          (cons (format "every string of up to three of ~a characters, and one in twelve of those of four" (length alphabet))
                (append short (for/list ([s (in-list four)] [k (in-naturals)] #:when (zero? (remainder k 12))) s)))]
         [else g])))
   (define texts (remove-duplicates (filter (lambda (s) (not (string-contains? s separator))) (append* (map cdr groups)))))
   (define official (file->string grammar-file))
   (define answers (ask texts official))
   (test-case "ANTLR answered for every text"
     (check-equal? (length answers) (length texts)))
   (define verdicts (for/list ([text (in-list texts)] [a (in-list answers)]) (verdict text a)))
   ;; tally : (Listof Symbol) (Listof String) -> (values count shown)   how many texts under each
   ;; verdict, and a few of each
   (define (tallied verdicts texts)
     (define tally (make-hash))
     (define shown (make-hash))
     (for ([v (in-list verdicts)] [text (in-list texts)])
       (hash-update! tally v add1 0)
       (when (< (length (hash-ref shown v '())) 4) (hash-update! shown v (lambda (l) (cons text l)) '())))
     (values (lambda (v) (hash-ref tally v 0))
             (lambda (v) (reverse (hash-ref shown v '())))
             (for/list ([(v n) (in-hash tally)] #:unless (memq v (append sames classes))) (cons v n))))
   (define-values (count shown unexplained) (tallied verdicts texts))
   (printf "  ANTLR, asked of HL7's fhirpath.g4 as published: ~a texts\n" (length texts))
   (printf "    the same: ~a — both read ~a and nest them the same way; both refuse ~a at the same token; both stop at the same character of ~a that hold what is no token\n"
           (apply + (map count sames)) (count 'read) (count 'refused) (count 'same-stop))
   (printf "    differing on purpose: ~a — `;` (this parser's program form) ~a; a calendar word as a name, read here ~a, refused here further on ~a; an escape that names half a surrogate pair ~a\n"
           (apply + (map count classes)) (count 'separator) (count 'calendar-read) (count 'calendar-place) (count 'surrogate))
   (for ([c (in-list classes)]) (printf "      ~a, e.g. ~s\n" c (shown c)))
   (for ([u (in-list unexplained)])
     (printf "    UNDER NO CLASS: ~a, ~a texts, e.g. ~s\n" (car u) (cdr u) (shown (car u))))
   (test-case "ANTLR's lexer and parser and the ones in use: the same tokens, the same texts read and nested the same way, the others refused at the same token — or a named class"
     (check-equal? unexplained '()))
   ;; the texts of the two classes that are this parser's departures, asked of the grammar with
   ;; those departures written in: no class is left
   (define departing
     (for/list ([text (in-list texts)] [v (in-list verdicts)] #:when (memq v '(separator calendar-read calendar-place))) text))
   (define again (ask departing (with-departures official)))
   (define-values (count* shown* unexplained*)
     (tallied (for/list ([text (in-list departing)] [a (in-list again)]) (verdict text a)) departing))
   (printf "  ANTLR, asked of the grammar with the two departures written in, about those ~a texts: both read ~a and nest them the same way; both refuse ~a at the same token; both stop at the same character of ~a; under a class ~a\n"
           (length departing) (count* 'read) (count* 'refused) (count* 'same-stop) (apply + (map count* classes)))
   (for ([u (in-list unexplained*)])
     (printf "    UNDER NO CLASS: ~a, ~a texts, e.g. ~s\n" (car u) (cdr u) (shown* (car u))))
   (test-case "with this parser's two departures written into the grammar, no difference is left in those texts"
     (check-equal? (length again) (length departing))
     (check-equal? unexplained* '())
     (check-equal? (map count* classes) '(0 0 0 0)))
   (test-case "the published expressions are in no class: ANTLR's parser reads each as the parser in use does"
     (define by-text (for/hash ([text (in-list texts)] [v (in-list verdicts)]) (values text v)))
     (for ([text (in-list (remove-duplicates (append suite-texts package-texts)))])
       (define v (hash-ref by-text text))
       (check-true (and (memq v sames) #t) (format "~s: ~a" text v))))
   (test-case "what programs call (parse-fhirpath-program) answers as the parser does, at the same place"
     (for ([text (in-list texts)])
       (check-true (public-agrees? text) (format "~s" text))))
   ;; the numbers CLAUDE.md and TESTING.md give (the packages' expressions, where fhir-spec is
   ;; installed, are all among the texts both read; the classes hold generated texts only)
   (test-case "the numbers the notes give"
     (check-true (>= (count 'read) (if (null? package-texts) 10000 12696)))
     (check-true (>= (count 'refused) 66839))
     (check-true (>= (count 'same-stop) 68630))
     (check-equal? (map count classes) '(3216 1947 2859 3))
     (check-equal? (list (count* 'read) (count* 'refused) (count* 'same-stop)) '(2100 5712 210)))])
