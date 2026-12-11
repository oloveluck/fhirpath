#lang racket/base

;;; print.rkt — FHIRPath AST -> canonical expression text.
;;;
;;; The StructureMap resource carries conditions/expressions as STRINGS; the FML parser produces
;;; ASTs (fp-* prefabs), so emission needs a printer. A structural recursion over the FHIRPath data
;;; definition; parenthesization is conservative (every binop operand that is itself a binop is
;;; wrapped; a type test where an arithmetic operator or a sign would otherwise take its left
;;; side), which is always correct if not always minimal.

(require racket/contract racket/match racket/string
         (only-in "parser/ast.rkt"
                  fp-lit fp-invoke fp-call fp-index fp-binop fp-unop fp-typeop fp-var fp-extern
                  dec-lit dec-lit-lexeme qty-lit qty-lit-number qty-lit-unit
                  date-lit date-lit-str datetime-lit datetime-lit-str time-lit time-lit-str calendar-word?
                  fp-desc fp-new long-lit))

(provide (contract-out [fhirpath->string (-> any/c string?)]))

(define (fhirpath->string ast)
  (match ast
    [(fp-lit v) (lit->string v)]
    [(fp-invoke #f name) (member-name name)]
    [(fp-invoke t name) (format "~a.~a" (wrap-target t) (member-name name))]
    [(fp-call #f name args) (format "~a(~a)" (member-name name) (args->string args))]
    [(fp-call t name args) (format "~a.~a(~a)" (wrap-target t) (member-name name) (args->string args))]
    [(fp-index t i) (format "~a[~a]" (wrap-target t) (fhirpath->string i))]
    [(fp-binop op l r)
     (format "~a ~a ~a" (wrap l) (op->string op) (if (memq op '(* / div mod + - &)) (wrap-test r) (wrap r)))]
    [(fp-unop op o) (format "~a~a" op (wrap-test o))]
    [(fp-typeop op o ty) (format "~a ~a ~a" (wrap o) op ty)]
    [(fp-var kind) (symbol->string kind)]
    [(fp-extern name) (format "%~a" (extern-name name))]
    [(fp-desc key) (format "~a desc" (fhirpath->string key))]
    [(fp-new type '()) (format "~a { : }" type)]
    [(fp-new type elements)
     (format "~a { ~a }" type
             (string-join (for/list ([el (in-list elements)])
                            (format "~a: ~a" (car el) (fhirpath->string (cdr el))))
                          ", "))]
    [_ (format "~a" ast)]))

(define (wrap x) (if (fp-binop? x) (format "(~a)" (fhirpath->string x)) (fhirpath->string x)))
;; a type test on the right of an arithmetic operator, or under a sign, keeps its parentheses too:
;; `1 + (a is T)` printed bare re-parses as `(1 + a) is T`, and `-(a is T)` as `(-a) is T`
(define (wrap-test x)
  (match x
    [(fp-typeop _ _ _) (format "(~a)" (fhirpath->string x))]
    [_ (wrap x)]))
;; extern-name : String -> String   an external constant's name as the grammar reads one after `%`:
;; bare when it is an identifier (a name of letters, digits and `_` that is not one of the words
;; that are operators or literals only), else delimited — `%\`us-zip\``
(define (extern-name name)
  (if (and (regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*$" name)
           (not (member name '("true" "false" "and" "or" "xor" "implies" "div" "mod"))))
      name
      (format "`~a`" (regexp-replace* #rx"[\\\\`]" name "\\\\&"))))
;; member-name : Symbol -> String   an element's or a function's name as the grammar reads one:
;; bare when it is an identifier, else delimited — ``text.`div`.exists()`` (a name that is one of
;; the operator or literal words printed bare read back as the operator: `text.div` is no path)
(define (member-name name) (extern-name (symbol->string name)))
;; the target of `.member`, `.f()` or `[i]` binds tighter than every operator, so an operator
;; target must keep its parentheses: `(value as CodeableConcept).text` printed bare re-parses as
;; the qualified TYPE `CodeableConcept.text`, and `(a | b).first()` as `a | b.first()`
(define (wrap-target x)
  (match x
    [(or (fp-binop _ _ _) (fp-unop _ _) (fp-typeop _ _ _)) (format "(~a)" (fhirpath->string x))]
    [_ (fhirpath->string x)]))
(define fp-binop? (lambda (x) (match x [(fp-binop _ _ _) #t] [_ #f])))
(define (args->string args) (string-join (map fhirpath->string args) ", "))
(define (op->string op) (if (eq? op 'union) "|" (symbol->string op)))

(define (lit->string v)
  (match v
    [(? string?) (format "'~a'" (escape-string v))]
    [#t "true"] [#f "false"]
    ['empty "{}"]
    [(? exact-integer?) (number->string v)]
    [(dec-lit lex) lex]
    ;; a calendar duration is written with its word bare (`5 days`), as the grammar's `unit` has it;
    ;; a UCUM unit is a quoted string (`5 'mg'`)
    [(qty-lit n u) (format (if (calendar-word? u) "~a ~a" "~a '~a'") (if (dec-lit? n) (dec-lit-lexeme n) n)
                           (if (calendar-word? u) u (escape-string u)))]
    [(date-lit s) (format "@~a" s)]
    [(datetime-lit s) (format "@~a" s)]
    [(time-lit s) (format "@T~a" s)]
    [(long-lit d) (format "~aL" d)]
    [_ (format "~a" v)]))
(define dec-lit? (lambda (x) (match x [(dec-lit _) #t] [_ #f])))
;; the FHIRPath string escapes, so a printed literal lexes back to the same value (`'\\d+'`)
(define (escape-string s)
  (apply string-append
         (for/list ([c (in-string s)])
           (case c
             [(#\\) "\\\\"] [(#\') "\\'"] [(#\newline) "\\n"] [(#\return) "\\r"] [(#\tab) "\\t"] [(#\page) "\\f"]
             [else (string c)]))))

(module+ test
  (require rackunit (only-in "parser/parse.rkt" parse-fhirpath))
  (define (roundtrip s) (fhirpath->string (parse-fhirpath s)))
  (check-equal? (roundtrip "linkId = 'patient.sex'") "linkId = 'patient.sex'")
  (check-equal? (roundtrip "item.answer.valueString") "item.answer.valueString")
  (check-equal? (roundtrip "a and b or c") "(a and b) or c")
  (check-equal? (roundtrip "name.where(use = 'official')") "name.where(use = 'official')")
  (check-equal? (roundtrip "(Observation.value as CodeableConcept).text") "(Observation.value as CodeableConcept).text")
  (check-equal? (roundtrip "(a | b).first()") "(a | b).first()")
  ;; a string literal keeps its escapes (the lexer unescapes, the printer escapes again)
  (check-equal? (roundtrip "a.matches('\\\\d+')") "a.matches('\\\\d+')")
  (check-equal? (parse-fhirpath (roundtrip "x = 'it\\'s'")) (parse-fhirpath "x = 'it\\'s'"))
  (check-equal? (roundtrip "(-x).abs()") "(-x).abs()")
  ;; a type test as an operand keeps its parentheses (`1 + a is T` is `(1 + a) is T`)
  (check-equal? (roundtrip "1 + (a is T)") "1 + (a is T)")
  (check-equal? (roundtrip "a is T + 1") "a is T + 1")
  (check-equal? (roundtrip "a is T and b | c is U") "a is T and (b | c is U)")
  (check-equal? (roundtrip "-(a is T)") "-(a is T)")
  (check-equal? (roundtrip "a is T.exists()") "(a is T).exists()")
  (check-equal? (roundtrip "- -a") "--a")
  ;; an external constant's name: bare when it is an identifier, else delimited
  (check-equal? (roundtrip "%resource.id = % `us-zip`") "%resource.id = %`us-zip`")
  (check-equal? (roundtrip "%'a b' | %`div` | %'it`s'") "(%`a b` | %`div`) | %`it\\`s`")
  ;; a member or function named by an operator word, or by no identifier, keeps its backticks
  (check-equal? (roundtrip "text.`div`.exists()") "text.`div`.exists()")
  (check-equal? (roundtrip "`div`") "`div`")
  (check-equal? (roundtrip "a.`b c`.`and`") "a.`b c`.`and`")
  (check-equal? (roundtrip "a.`mod`()") "a.`mod`()")
  ;; print∘parse is a fixpoint: re-parsing the printed text yields the same AST
  ;; quantities: a calendar duration bare (it printed `5 'days'`), a UCUM unit quoted
  (check-equal? (roundtrip "%value + 5 days") "%value + 5 days")
  (check-equal? (roundtrip "1 'month'") "1 month")
  (check-equal? (roundtrip "4.0 'mg'") "4.0 'mg'")
  (check-equal? (roundtrip "1 '[in_i]'") "1 '[in_i]'")
  (for ([s '("linkId.value in ('patient.sex')" "%value + 5 days" "iif(x, 'a', 'b')" "1.5 'mm[Hg]'"
             "1 + (a is T)" "a is T * 2 + 1" "a as S.T.f()[0]" "- - a" "%`us-zip`" "%'a\\\\b'" "x is sort" "Patient.day"
             "text.`div`.exists()" "a.`true`" "`implies`" "a.`xor`(1)" "a.`9x`" "a.`é`")])
    (check-equal? (parse-fhirpath (fhirpath->string (parse-fhirpath s)))
                  (parse-fhirpath s))))
