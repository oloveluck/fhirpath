#lang racket/base

;;; descent.rkt — THE PARSER of FHIRPath: tokens to the AST, by recursive descent, written by hand.
;;;
;;; The grammar it reads is published by HL7 (fhirpath.g4, FHIRPath 3.0.0's, vendored under
;;; tests/vendor) and here as a brag grammar ported from it (grammar.rkt). Neither is what runs:
;;; this module is. The two published grammars are held to it:
;;;   - tests/descent-test.rkt: the parser brag builds from grammar.rkt, lowered by ast.rkt, gives
;;;     the AST this one gives, or refuses at the token this one refuses at;
;;;   - tests/antlr-test.rkt: the parser ANTLR builds from HL7's own fhirpath.g4 reads the texts
;;;     this one reads, nests them the same way, and refuses the others at the same token.
;;;
;;; The token refused is the first that no expression could hold where it stands; the end of the
;;; text counts as one ("the expression ends after …").
;;;
;;; The g4 is ONE left-recursive rule whose alternatives stand in order of precedence, and this
;;; parser reads what the parser ANTLR makes of it reads. That is the precedence cascade below,
;;; with three things the plain cascade would not have (grammar.rkt's header says each):
;;; a sign's operand may be signed again; after a type test (`a is T`) what follows applies to the
;;; test (`a is T.f()`, `a is T[0]`, `a is T * 2 + 1`); and a `.name` after a type's name is part
;;; of the type's name unless a `(` follows it.
;;;
;;; A number's unit is a calendar word (`year` … `milliseconds`, tokens of their own) or a quoted
;;; UCUM unit, as the g4 has it: never another word. `5 is Integer` is a type test, `x.sort(5 desc)`
;;; sorts by 5 downwards, `5 is` is refused at its end and `5 mg` at `mg`. No text reads two ways,
;;; and the parser never goes back: one token ahead chooses, two after a type's name, and an
;;; instance selector's `Type.Name {` is looked for ahead.
;;;
;;; Where this is not the g4 (grammar.rkt): `;` between the expressions of a program, and the
;;; calendar words as names (`Patient.day`).
;;;
;;; A Token is a `tok` (token.rkt). Its type is its Kind, a symbol, which is what the parser
;;; chooses by: a named token (NUMBER LONG STRING BOOL IDENTIFIER DATE DATETIME TIME) or the text
;;; of an operator or word the grammar writes as a literal (`and`, `days`, `|.|`, `<=` …).
;;; A Cursor is (cursor tokens i stop): a vector of the text's tokens (spaces and comments left
;;; out); the index of the next one; and the way out with a refusal. Reading advances it by
;;; mutation, local to one parse.
;;; A Refused is (refused at): the index of the token that cannot stand where it does; the number
;;; of tokens when the text ends where more is needed.
;;;
;;; The grammar, lowest precedence first (grammar.rkt):
;;;   expr        : implies
;;;   implies     : or ("implies" or)*            or     : and (("or"|"xor") and)*
;;;   and         : membership ("and" membership)*
;;;   membership  : equality (("in"|"contains") equality)*
;;;   equality    : inequality (("="|"!="|"~"|"!~") inequality)*
;;;   inequality  : union (("<="|">="|"<"|">") union)*
;;;   union       : type ("|" type)*
;;;   type        : additive (("is"|"as") type-spec typed-tail*)*
;;;   typed-tail  : "." (function-call | special-var | member) | "[" expr "]"
;;;               | ("*"|"/"|"div"|"mod") unary | ("+"|"-"|"&") multiplicative
;;;   additive    : multiplicative (("+"|"-"|"&") multiplicative)*
;;;   multiplicative : unary (("*"|"/"|"div"|"mod") unary)*
;;;   unary       : ("+"|"-") unary | postfix
;;;   postfix     : primary ("." (function-call | member | special-var) | "[" expr "]")*
;;;   primary     : literal | instance-selector | function-call | member | special-var
;;;               | "%" (name | STRING) | "(" expr ")"
;;;   function-call : "sort" "(" (expr ("asc"|"desc")? ("," …)*)? ")" | identifier "(" args? ")"
;;;   member      : name
;;;   instance-selector : name ("." name)* "{" (":" | name ":" expr ("," …)*) "}"
;;;   type-spec   : name ("." name)*                 (a "." name before "(" is a typed-tail)
;;;   name        : identifier | "sort"
;;;   identifier  : IDENTIFIER | "as" | "is" | "in" | "contains" | "asc" | "desc" | calendar-word
;;;   literal     : NUMBER unit? | LONG | STRING | BOOL | DATE | DATETIME | TIME | "{" "}"
;;;   unit        : calendar-word | STRING

(require racket/contract
         "token.rkt"
         "ast.rkt")

(provide
 (struct-out refused)
 (contract-out
  ;; descend-program : (listof Token) -> (listof AST) | Refused   the `;`-separated expressions,
  ;; or which token the text cannot hold
  [descend-program (-> list? (or/c refused? (listof any/c)))]))

(struct refused (at) #:transparent)
(struct cursor (tokens [i #:mutable] stop))

;; ---- the cursor ---------------------------------------------------------------------------------
;; peek : Cursor [Nat] -> Token|#f   the token `ahead` places on, without reading it
(define (peek c [ahead 0])
  (define j (+ (cursor-i c) ahead))
  (and (< j (vector-length (cursor-tokens c))) (vector-ref (cursor-tokens c) j)))
;; peek-kind : Cursor [Nat] -> Kind|#f   its kind: the token's type
(define (peek-kind c [ahead 0])
  (define j (+ (cursor-i c) ahead))
  (and (< j (vector-length (cursor-tokens c))) (tok-type (vector-ref (cursor-tokens c) j))))
;; next! : Cursor -> Token   reads one; refuses the end of the text
(define (next! c)
  (define t (peek c))
  (unless t (refuse c))
  (set-cursor-i! c (add1 (cursor-i c)))
  t)
;; next-kind! : Cursor -> Kind   reads one, for its kind (an operator's or a word's own text)
(define (next-kind! c) (tok-type (next! c)))
;; at? : Cursor (listof Kind) -> Boolean   the next token is one of these kinds
(define (at? c kinds) (and (memq (peek-kind c) kinds) #t))

;; refuse : Cursor -> (does not return)   the next token cannot stand here (or the text ends here)
(define (refuse c) ((cursor-stop c) (refused (cursor-i c))))
;; expect! : Cursor Kind -> Token   reads a token of this kind, else refuses
(define (expect! c k) (if (eq? (peek-kind c) k) (next! c) (refuse c)))

;; ---- the program --------------------------------------------------------------------------------
(define (descend-program tokens)
  (let/ec stop
    (define c (cursor (list->vector tokens) 0 stop))
    (define first (expr c))
    (define rest
      (let loop ()
        (cond [(eq? (peek-kind c) '|;|) (next! c) (let ([e (expr c)]) (cons e (loop)))]
              [else '()])))
    (if (peek c) (refuse c) (cons first rest))))   ; a token left over

;; ---- the precedence cascade ---------------------------------------------------------------------
;; binary : (listof Kind) (Cursor -> AST) -> (Cursor -> AST)   operand (op operand)*, folded to the left
(define ((binary ops operand) c)
  (let loop ([acc (operand c)])
    (if (at? c ops)
        (let* ([op (operator (next-kind! c))] [rhs (operand c)])
          (loop (fp-binop op acc rhs)))
        acc)))
;; operator : Kind -> Symbol   the AST's name of an operator: its text (`|` is union)
(define (operator k) (if (eq? k '\|) 'union k))

(define implies-expr (binary '(implies) (lambda (c) (or-expr c))))
(define or-expr (binary '(or xor) (lambda (c) (and-expr c))))
(define and-expr (binary '(and) (lambda (c) (membership-expr c))))
(define membership-expr (binary '(in contains) (lambda (c) (equality-expr c))))
(define equality-expr (binary '(= != ~ !~) (lambda (c) (inequality-expr c))))
(define inequality-expr (binary '(<= >= < >) (lambda (c) (union-expr c))))
(define union-expr (binary '(\|) (lambda (c) (type-expr c))))
(define additive-expr (binary '(+ - &) (lambda (c) (multiplicative-expr c))))
(define multiplicative-expr (binary '(* / div mod) (lambda (c) (unary-expr c))))
(define (expr c) (implies-expr c))

;; type-expr : additive (("is"|"as") type-spec typed-tail*)*
;; After a type test the g4 has no operand left to bind what follows (its right side is a type's
;; name, not an expression), so an invocation, an indexer, a multiplication or an addition that
;; follows takes the whole test as its left operand; the right operand of `*` is a unary and of
;; `+` a multiplicative, as everywhere.
(define (type-expr c)
  (let loop ([acc (additive-expr c)] [typed? #f])
    (cond
      [(at? c '(is as))
       (let* ([op (next-kind! c)] [type (type-spec c)])
         (loop (fp-typeop op acc type) #t))]
      [(not typed?) acc]
      [(at? c '(|.| |[|)) (loop (postfix-tail c acc) #t)]
      [(at? c '(* / div mod))
       (let* ([op (next-kind! c)] [rhs (unary-expr c)]) (loop (fp-binop op acc rhs) #t))]
      [(at? c '(+ - &))
       (let* ([op (next-kind! c)] [rhs (multiplicative-expr c)]) (loop (fp-binop op acc rhs) #t))]
      [else acc])))

;; type-spec : name ("." name)*   -> the dotted name as one symbol (`System.Integer`)
;; A `.name` goes on with the type's name unless a `(` follows it: then it is a function called on
;; the type test (`a is T.exists()`). The g4 reads `a is T.x` two ways and ANTLR takes the longer
;; name; with a `(` after `x` only the call reads.
(define (type-spec c)
  (let loop ([parts (list (name c))])
    (cond
      [(and (eq? (peek-kind c) '|.|) (name-kind? (peek-kind c 1)) (not (eq? (peek-kind c 2) '|(|)))
       (next! c)
       (loop (cons (name c) parts))]
      [(null? (cdr parts)) (car parts)]
      [else (string->symbol (apply string-append (add-dots (reverse (map symbol->string parts)))))])))
(define (add-dots xs) (if (or (null? xs) (null? (cdr xs))) xs (list* (car xs) "." (add-dots (cdr xs)))))

;; unary-expr : ("+"|"-") unary | postfix
(define (unary-expr c)
  (if (at? c '(+ -))
      (let ([op (next-kind! c)]) (fp-unop op (unary-expr c)))
      (postfix-expr c)))

;; postfix-expr : primary tail*
(define (postfix-expr c)
  (let loop ([acc (primary c)])
    (if (at? c '(|.| |[|)) (loop (postfix-tail c acc)) acc)))

;; postfix-tail : Cursor AST -> AST   "." (function-call | member | special-var) | "[" expr "]",
;; on its target
(define (postfix-tail c acc)
  (case (next-kind! c)
    [(|.|)
     (cond [(at? c '($this $index $total)) (fp-invoke acc (next-kind! c))]
           [(eq? (peek-kind c) 'sort)
            (next! c)
            (if (eq? (peek-kind c) '|(|) (fp-call acc 'sort (sort-keys c)) (fp-invoke acc 'sort))]
           [else (define step (identifier c))
                 (if (eq? (peek-kind c) '|(|) (fp-call acc step (arguments c)) (fp-invoke acc step))])]
    [else (define index (expr c))
          (expect! c '|]|)
          (fp-index acc index)]))

;; primary : literal | instance-selector | function-call | member | special-var
;;         | "%" (name | STRING) | "(" expr ")"
(define (primary c)
  (define k (peek-kind c))
  (cond
    [(not k) (refuse c)]
    [(eq? k 'IDENTIFIER)
     (cond [(selector-ahead? c) (instance-selector c)]
           [else (define step (identifier c))
                 (if (eq? (peek-kind c) '|(|) (fp-call #f step (arguments c)) (fp-invoke #f step))])]
    [(eq? k '|(|) (next! c) (begin0 (expr c) (expect! c '|)|))]
    [(memq k '($this $index $total)) (fp-var (next-kind! c))]
    [(eq? k '%)
     (next! c)
     (if (eq? (peek-kind c) 'STRING)
         (fp-extern (tok-val (next! c)))
         (fp-extern (symbol->string (name c))))]
    [(and (name-kind? k) (selector-ahead? c)) (instance-selector c)]
    [(eq? k 'sort)
     (next! c)
     (if (eq? (peek-kind c) '|(|) (fp-call #f 'sort (sort-keys c)) (fp-invoke #f 'sort))]
    [(identifier-kind? k)
     (define step (identifier c))
     (if (eq? (peek-kind c) '|(|) (fp-call #f step (arguments c)) (fp-invoke #f step))]
    [else (literal c)]))

;; selector-ahead? : Cursor -> Boolean   name ("." name)* then "{": an instance selector
(define (selector-ahead? c)
  (let loop ([j 1])
    (define k (peek-kind c j))
    (cond [(eq? k '|{|) #t]
          [(and (eq? k '|.|) (name-kind? (peek-kind c (add1 j)))) (loop (+ j 2))]
          [else #f])))

;; instance-selector : qualified-name "{" (":" | element (", " element)*) "}"
(define (instance-selector c)
  (define type (type-spec c))
  (expect! c '|{|)
  (cond
    [(eq? (peek-kind c) ':) (next! c) (expect! c '|}|) (fp-new type '())]
    [else
     (let loop ([elements '()])
       (define element (name c))
       (expect! c ':)
       (define el (cons element (expr c)))
       (cond [(eq? (peek-kind c) '|,|) (next! c) (loop (cons el elements))]
             [else (expect! c '|}|) (fp-new type (reverse (cons el elements)))]))]))

;; sort-keys : Cursor -> (listof AST)   "(" (key ("," key)*)? ")", a key `expr ("asc"|"desc")?`
(define (sort-keys c)
  (expect! c '|(|)
  (define (key)
    (define e (expr c))
    (case (peek-kind c)
      [(asc) (next! c) e]
      [(desc) (next! c) (fp-desc e)]
      [else e]))
  (cond
    [(eq? (peek-kind c) '|)|) (next! c) '()]
    [else (let loop ([keys (list (key))])
            (cond [(eq? (peek-kind c) '|,|) (next! c) (loop (cons (key) keys))]
                  [else (expect! c '|)|) (reverse keys)]))]))

;; arguments : Cursor -> (listof AST)   "(" (expr ("," expr)*)? ")"
(define (arguments c)
  (expect! c '|(|)
  (cond
    [(eq? (peek-kind c) '|)|) (next! c) '()]
    [else (let loop ([args (list (expr c))])
            (cond [(eq? (peek-kind c) '|,|) (next! c) (loop (cons (expr c) args))]
                  [else (expect! c '|)|) (reverse args)]))]))

;; identifier : Cursor -> Symbol   IDENTIFIER, or a word the grammar lets name a member, a function
;; or a type: the operators `as` `is` `in` `contains`, sort()'s `asc` `desc`, the calendar words
(define calendar-kinds
  '(year month week day hour minute second millisecond years months weeks days hours minutes seconds milliseconds))
(define name-words (append '(as is in contains asc desc) calendar-kinds))
(define (identifier-kind? k) (or (eq? k 'IDENTIFIER) (and (memq k name-words) #t)))
(define (identifier c)
  (unless (identifier-kind? (peek-kind c)) (refuse c))
  (define t (next! c))
  (if (eq? (tok-type t) 'IDENTIFIER) (tok-val t) (tok-type t)))
;; name : Cursor -> Symbol   an identifier, or `sort` (which names anything but a function: `sort(`
;; is the sort rule)
(define (name-kind? k) (or (identifier-kind? k) (eq? k 'sort)))
(define (name c)
  (if (eq? (peek-kind c) 'sort) (begin (next! c) 'sort) (identifier c)))

;; literal : NUMBER unit? | LONG | STRING | BOOL | DATE | DATETIME | TIME | "{" "}"
;; unit    : calendar-word | STRING
(define (literal c)
  (define t (next! c))
  (define v (tok-val t))
  (case (tok-type t)
    [(NUMBER)
     (define n (if (decimal-lexeme? v) (dec-lit v) (string->number v)))
     (define unit (peek-kind c))
     (cond [(eq? unit 'STRING) (fp-lit (qty-lit n (tok-val (next! c))))]
           [(memq unit calendar-kinds) (fp-lit (qty-lit n (tok-val (next! c))))]
           [else (fp-lit n)])]
    [(LONG STRING BOOL DATE DATETIME TIME) (fp-lit v)]
    [(|{|) (expect! c '|}|) (fp-lit 'empty)]
    ;; no literal begins with this token: it is the one refused
    [else (set-cursor-i! c (sub1 (cursor-i c))) (refuse c)]))
;; decimal-lexeme? : String -> Boolean   a number written with a `.`
(define (decimal-lexeme? v) (for/or ([ch (in-string v)]) (char=? ch #\.)))

(module+ test
  (require rackunit)
  ;; tokens by hand: (kind value) pairs
  (define (toks . kvs)
    (for/list ([kv (in-list kvs)])
      (tok (if (string? (car kv)) (string->symbol (car kv)) (car kv)) (cdr kv) #f #f #f #f)))
  (define (id s) (cons 'IDENTIFIER (string->symbol s)))
  (define (op s) (cons s s))
  (check-equal? (descend-program (toks (id "Patient") (op ".") (id "name") (op ".") (id "given")))
                (list (fp-invoke (fp-invoke (fp-invoke #f 'Patient) 'name) 'given)))
  ;; precedence and associativity
  (check-equal? (descend-program (toks (id "a") (op "or") (id "b") (op "and") (id "c")))
                (list (fp-binop 'or (fp-invoke #f 'a) (fp-binop 'and (fp-invoke #f 'b) (fp-invoke #f 'c)))))
  (check-equal? (descend-program (toks (cons 'NUMBER "1") (op "-") (cons 'NUMBER "2") (op "-") (cons 'NUMBER "3")))
                (list (fp-binop '- (fp-binop '- (fp-lit 1) (fp-lit 2)) (fp-lit 3))))
  (check-equal? (descend-program (toks (op "-") (id "a") (op "*") (id "b")))
                (list (fp-binop '* (fp-unop '- (fp-invoke #f 'a)) (fp-invoke #f 'b))))
  ;; type specifiers, keywords as names
  (check-equal? (descend-program (toks (id "x") (op "is") (id "System") (op ".") (id "Decimal")))
                (list (fp-typeop 'is (fp-invoke #f 'x) 'System.Decimal)))
  (check-equal? (descend-program (toks (id "Patient") (op ".") (op "contains")))
                (list (fp-invoke (fp-invoke #f 'Patient) 'contains)))
  ;; quantities: a unit is a quoted text or a word that is no operator
  (check-equal? (descend-program (toks (cons 'NUMBER "4") (cons 'STRING "mg"))) (list (fp-lit (qty-lit 4 "mg"))))
  (check-equal? (descend-program (toks (cons 'NUMBER "4") (op "days"))) (list (fp-lit (qty-lit 4 "days"))))
  ;; … and a calendar word is a name everywhere else
  (check-equal? (descend-program (toks (id "Patient") (op ".") (op "day")))
                (list (fp-invoke (fp-invoke #f 'Patient) 'day)))
  (check-equal? (descend-program (toks (cons 'NUMBER "4") (id "mg"))) (refused 1))
  ;; a sign's operand may be signed again
  (check-equal? (descend-program (toks (op "-") (op "+") (id "a")))
                (list (fp-unop '- (fp-unop '+ (fp-invoke #f 'a)))))
  ;; after a type test: what follows applies to the test
  (check-equal? (descend-program (toks (id "a") (op "is") (id "T") (op ".") (id "f") (op "(") (op ")")))
                (list (fp-call (fp-typeop 'is (fp-invoke #f 'a) 'T) 'f '())))
  (check-equal? (descend-program (toks (id "a") (op "is") (id "S") (op ".") (id "T") (op ".") (id "f") (op "(") (op ")") (op ".") (id "g")))
                (list (fp-invoke (fp-call (fp-typeop 'is (fp-invoke #f 'a) 'S.T) 'f '()) 'g)))
  (check-equal? (descend-program (toks (id "a") (op "is") (id "T") (op ".") (op "$this")))
                (list (fp-invoke (fp-typeop 'is (fp-invoke #f 'a) 'T) '$this)))
  (check-equal? (descend-program (toks (id "a") (op "as") (id "T") (op "[") (cons 'NUMBER "0") (op "]")))
                (list (fp-index (fp-typeop 'as (fp-invoke #f 'a) 'T) (fp-lit 0))))
  (check-equal? (descend-program (toks (id "a") (op "is") (id "T") (op "*") (id "b") (op "+") (id "c") (op "*") (id "d") (op "is") (id "U")))
                (list (fp-typeop 'is
                                 (fp-binop '+ (fp-binop '* (fp-typeop 'is (fp-invoke #f 'a) 'T) (fp-invoke #f 'b))
                                           (fp-binop '* (fp-invoke #f 'c) (fp-invoke #f 'd)))
                                 'U)))
  ;; `sort` is a name wherever it is no function
  (check-equal? (descend-program (toks (id "x") (op "is") (op "sort"))) (list (fp-typeop 'is (fp-invoke #f 'x) 'sort)))
  (check-equal? (descend-program (toks (op "sort") (op "{") (op "sort") (op ":") (cons 'NUMBER "1") (op "}")))
                (list (fp-new 'sort (list (cons 'sort (fp-lit 1))))))
  ;; external constants: `%` and a name or a string
  (check-equal? (descend-program (toks (op "%") (id "context"))) (list (fp-extern "context")))
  (check-equal? (descend-program (toks (op "%") (op "sort"))) (list (fp-extern "sort")))
  (check-equal? (descend-program (toks (op "%") (cons 'STRING "a b"))) (list (fp-extern "a b")))
  (check-equal? (descend-program (toks (op "%") (op "div"))) (refused 1))
  ;; a word that is an operator and a name is the operator after a number
  (check-equal? (descend-program (toks (cons 'NUMBER "5") (op "in") (id "x")))
                (list (fp-binop 'in (fp-lit 5) (fp-invoke #f 'x))))
  (check-equal? (descend-program (toks (cons 'NUMBER "5") (op "is") (id "Integer")))
                (list (fp-typeop 'is (fp-lit 5) 'Integer)))
  (check-equal? (descend-program (toks (cons 'NUMBER "5") (op "is") (op "is")))
                (list (fp-typeop 'is (fp-lit 5) 'is)))
  (check-equal? (descend-program (toks (cons 'NUMBER "5") (op "is"))) (refused 2))
  (check-equal? (descend-program (toks (cons 'NUMBER "5") (op "in") (op "+") (cons 'NUMBER "3")))
                (list (fp-binop 'in (fp-lit 5) (fp-unop '+ (fp-lit 3)))))
  (check-equal? (descend-program (toks (id "x") (op ".") (op "sort") (op "(") (cons 'NUMBER "5") (op "desc") (op ")")))
                (list (fp-call (fp-invoke #f 'x) 'sort (list (fp-desc (fp-lit 5))))))
  ;; programs
  (check-equal? (length (descend-program (toks (id "a") (op ";") (id "b")))) 2)
  ;; what is no FHIRPath: the first token no expression could hold there, or the end
  (check-equal? (descend-program (toks (id "a") (op ")"))) (refused 1))
  (check-equal? (descend-program (toks (id "a") (op "."))) (refused 2))
  (check-equal? (descend-program (toks (id "a") (op ".") (cons 'NUMBER "1"))) (refused 2))
  (check-equal? (descend-program (toks (id "x") (op "is") (id "T") (op ".") (op "("))) (refused 4))
  (check-equal? (descend-program (toks (id "a") (op "(") (id "b") (op ",") (op ")"))) (refused 4))
  (check-equal? (descend-program (toks (cons 'NUMBER "5") (op "is") (op "is") (op ")"))) (refused 3))
  (check-equal? (descend-program (toks (cons 'NUMBER "5") (op "desc"))) (refused 1))
  (check-equal? (descend-program '()) (refused 0)))
