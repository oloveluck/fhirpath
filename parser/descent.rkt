#lang racket/base

;;; descent.rkt — THE PARSER of FHIRPath: tokens to the AST, by recursive descent, written by hand.
;;;
;;; The grammar it reads is published by HL7 (fhirpath.g4, vendored under tests/vendor) and here
;;; as a brag grammar ported from it (grammar.rkt). Neither is what runs: this module is. brag's
;;; general parser costs ~1 ms an expression; this one reads the grammar's precedence cascade
;;; directly, a token at a time. The published grammar is held to it (tests/descent-test.rkt): for
;;; every text of the corpus the parser brag builds from grammar.rkt, lowered by ast.rkt, gives the
;;; AST this one gives, or refuses at the token this one refuses at.
;;;
;;; The token refused is the first that no expression could hold where it stands; the end of the
;;; text counts as one ("the expression ends after …").
;;;
;;; A number's unit is a calendar word (an IDENTIFIER token, which parse.rkt holds to the calendar's
;;; words) or a quoted UCUM unit, as the g4 has it: never one of the words that are operators and
;;; names (`as` `is` `in` `contains` `asc` `desc`). So `5 is Integer` is a type test, `x.sort(5 desc)`
;;; sorts by 5 downwards, and `5 is` is refused at its end. (Until 2026-12-07 the brag grammar let
;;; any name be a unit, which made such texts read two ways; the g4 never did.) No text reads two
;;; ways, and the parser never goes back: one token ahead chooses, and an instance selector's
;;; `Type.Name {` is looked for ahead.
;;;
;;; A Token is a brag token-struct whose type is a symbol: a named token (NUMBER STRING BOOL
;;; IDENTIFIER DATE DATETIME TIME EXTERNAL) or the text of an operator/keyword (`and`, `.`, `<=` …),
;;; which `kind` gives as a string.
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
;;;   type        : additive (("is"|"as") type-spec)*
;;;   additive    : multiplicative (("+"|"-"|"&") multiplicative)*
;;;   multiplicative : unary (("*"|"/"|"div"|"mod") unary)*
;;;   unary       : ("+"|"-")? postfix
;;;   postfix     : primary ("." (function-call | member | special-var) | "[" expr "]")*
;;;   primary     : literal | instance-selector | function-call | member | special-var | EXTERNAL
;;;               | "(" expr ")"
;;;   function-call : "sort" "(" (expr ("asc"|"desc")? ("," …)*)? ")" | identifier "(" args? ")"
;;;   member      : identifier | "sort"
;;;   instance-selector : identifier ("." identifier)* "{" (":" | identifier ":" expr ("," …)*) "}"
;;;   identifier  : IDENTIFIER | "as" | "is" | "in" | "contains" | "asc" | "desc"
;;;   literal     : NUMBER unit? | LONG | STRING | BOOL | DATE | DATETIME | TIME | "{" "}"
;;;   unit        : IDENTIFIER | STRING

(require racket/contract
         (only-in brag/support token-struct-type token-struct-val)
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
;; kind : Token -> Symbol|String   a token's type: a named token's symbol, an operator's or
;; keyword's text (brag keeps both as symbols: `|and|`, `|.|`)
(define named-kinds '(NUMBER LONG STRING BOOL IDENTIFIER DATE DATETIME TIME EXTERNAL))
(define (kind t)
  (define k (token-struct-type t))
  (if (memq k named-kinds) k (symbol->string k)))
;; peek : Cursor [Nat] -> Token|#f   the token `ahead` places on, without reading it
(define (peek c [ahead 0])
  (define j (+ (cursor-i c) ahead))
  (and (< j (vector-length (cursor-tokens c))) (vector-ref (cursor-tokens c) j)))
;; peek-kind : Cursor [Nat] -> kind|#f
(define (peek-kind c [ahead 0]) (let ([t (peek c ahead)]) (and t (kind t))))
;; next! : Cursor -> Token   reads one; refuses the end of the text
(define (next! c)
  (define t (peek c))
  (unless t (refuse c))
  (set-cursor-i! c (add1 (cursor-i c)))
  t)
;; at? : Cursor kinds -> Boolean   the next token is one of these kinds
(define (at? c kinds) (and (member (peek-kind c) kinds) #t))

;; refuse : Cursor -> (does not return)   the next token cannot stand here (or the text ends here)
(define (refuse c) ((cursor-stop c) (refused (cursor-i c))))
;; expect! : Cursor kind -> Token   reads a token of this kind, else refuses
(define (expect! c k) (if (equal? (peek-kind c) k) (next! c) (refuse c)))

;; ---- the program --------------------------------------------------------------------------------
(define (descend-program tokens)
  (let/ec stop
    (define c (cursor (list->vector tokens) 0 stop))
    (define first (expr c))
    (define rest
      (let loop ()
        (cond [(equal? (peek-kind c) ";") (next! c) (let ([e (expr c)]) (cons e (loop)))]
              [else '()])))
    (if (peek c) (refuse c) (cons first rest))))   ; a token left over

;; ---- the precedence cascade ---------------------------------------------------------------------
;; binary : Cursor (listof op) (Cursor -> AST) -> AST   operand (op operand)*, folded to the left
(define ((binary ops operand) c)
  (let loop ([acc (operand c)])
    (if (at? c ops)
        (let* ([op (op->symbol (kind (next! c)))] [rhs (operand c)])
          (loop (fp-binop op acc rhs)))
        acc)))
;; op->symbol : String -> Symbol   the AST's name of an operator (`|` is union)
(define (op->symbol s) (if (equal? s "|") 'union (string->symbol s)))

(define (expr c) (implies-expr c))
(define (implies-expr c) ((binary '("implies") or-expr) c))
(define (or-expr c) ((binary '("or" "xor") and-expr) c))
(define (and-expr c) ((binary '("and") membership-expr) c))
(define (membership-expr c) ((binary '("in" "contains") equality-expr) c))
(define (equality-expr c) ((binary '("=" "!=" "~" "!~") inequality-expr) c))
(define (inequality-expr c) ((binary '("<=" ">=" "<" ">") union-expr) c))
(define (union-expr c) ((binary '("|") type-expr) c))
(define (additive-expr c) ((binary '("+" "-" "&") multiplicative-expr) c))
(define (multiplicative-expr c) ((binary '("*" "/" "div" "mod") unary-expr) c))

;; type-expr : additive (("is"|"as") type-spec)*
(define (type-expr c)
  (let loop ([acc (additive-expr c)])
    (if (at? c '("is" "as"))
        (let* ([op (string->symbol (kind (next! c)))] [type (type-spec c)])
          (loop (fp-typeop op acc type)))
        acc)))

;; type-spec : identifier ("." identifier)*   -> the dotted name as one symbol (`System.Integer`)
;; (a `.` after a type's name can only go on with the name: what follows it is an identifier)
(define (type-spec c)
  (let loop ([parts (list (identifier c))])
    (if (equal? (peek-kind c) ".")
        (begin (next! c) (loop (cons (identifier c) parts)))
        (string->symbol (apply string-append (add-dots (reverse (map symbol->string parts))))))))
(define (add-dots xs) (if (or (null? xs) (null? (cdr xs))) xs (list* (car xs) "." (add-dots (cdr xs)))))

;; unary-expr : ("+"|"-")? postfix
(define (unary-expr c)
  (if (at? c '("+" "-"))
      (let ([op (string->symbol (kind (next! c)))]) (fp-unop op (postfix-expr c)))
      (postfix-expr c)))

;; postfix-expr : primary tail*
(define (postfix-expr c)
  (let loop ([acc (primary c)])
    (case (peek-kind c)
      [(".")
       (next! c)
       (cond [(at? c '("$this" "$index" "$total")) (loop (fp-invoke acc (string->symbol (kind (next! c)))))]
             [(equal? (peek-kind c) "sort")
              (next! c)
              (if (equal? (peek-kind c) "(")
                  (loop (fp-call acc 'sort (sort-keys c)))
                  (loop (fp-invoke acc 'sort)))]
             [else (define name (identifier c))
                   (if (equal? (peek-kind c) "(")
                       (loop (fp-call acc name (arguments c)))
                       (loop (fp-invoke acc name)))])]
      [("[") (next! c)
             (define index (expr c))
             (expect! c "]")
             (loop (fp-index acc index))]
      [else acc])))

;; primary : literal | function-call | identifier | special-var | EXTERNAL | "(" expr ")"
(define (primary c)
  (define k (peek-kind c))
  (cond
    [(not k) (refuse c)]
    [(equal? k "(") (next! c) (begin0 (expr c) (expect! c ")"))]
    [(member k '("$this" "$index" "$total")) (fp-var (string->symbol (kind (next! c))))]
    [(eq? k 'EXTERNAL) (fp-extern (token-struct-val (next! c)))]
    [(equal? k "sort")
     (next! c)
     (if (equal? (peek-kind c) "(") (fp-call #f 'sort (sort-keys c)) (fp-invoke #f 'sort))]
    [(and (identifier-kind? k) (selector-ahead? c)) (instance-selector c)]
    [(identifier-kind? k)
     (define name (identifier c))
     (if (equal? (peek-kind c) "(") (fp-call #f name (arguments c)) (fp-invoke #f name))]
    [else (literal c)]))

;; selector-ahead? : Cursor -> Boolean   identifier ("." identifier)* then "{": an instance selector
(define (selector-ahead? c)
  (let loop ([j 1])
    (define k (peek-kind c j))
    (cond [(equal? k "{") #t]
          [(and (equal? k ".") (identifier-kind? (peek-kind c (add1 j)))) (loop (+ j 2))]
          [else #f])))

;; instance-selector : qualified-name "{" (":" | element (", " element)*) "}"
(define (instance-selector c)
  (define type (type-spec c))
  (expect! c "{")
  (cond
    [(equal? (peek-kind c) ":") (next! c) (expect! c "}") (fp-new type '())]
    [else
     (let loop ([elements '()])
       (define name (identifier c))
       (expect! c ":")
       (define el (cons name (expr c)))
       (cond [(equal? (peek-kind c) ",") (next! c) (loop (cons el elements))]
             [else (expect! c "}") (fp-new type (reverse (cons el elements)))]))]))

;; sort-keys : Cursor -> (listof AST)   "(" (key ("," key)*)? ")", a key `expr ("asc"|"desc")?`
(define (sort-keys c)
  (expect! c "(")
  (define (key)
    (define e (expr c))
    (case (peek-kind c)
      [("asc") (next! c) e]
      [("desc") (next! c) (fp-desc e)]
      [else e]))
  (cond
    [(equal? (peek-kind c) ")") (next! c) '()]
    [else (let loop ([keys (list (key))])
            (cond [(equal? (peek-kind c) ",") (next! c) (loop (cons (key) keys))]
                  [else (expect! c ")") (reverse keys)]))]))

;; arguments : Cursor -> (listof AST)   "(" (expr ("," expr)*)? ")"
(define (arguments c)
  (expect! c "(")
  (cond
    [(equal? (peek-kind c) ")") (next! c) '()]
    [else (let loop ([args (list (expr c))])
            (cond [(equal? (peek-kind c) ",") (next! c) (loop (cons (expr c) args))]
                  [else (expect! c ")") (reverse args)]))]))

;; identifier : Cursor -> Symbol   IDENTIFIER, or a keyword the grammar lets name a member or type
(define (identifier-kind? k) (or (eq? k 'IDENTIFIER) (and (member k '("as" "is" "in" "contains" "asc" "desc")) #t)))
(define (identifier c)
  (unless (identifier-kind? (peek-kind c)) (refuse c))
  (define t (next! c))
  (define v (token-struct-val t))
  (if (eq? (kind t) 'IDENTIFIER) (if (symbol? v) v (string->symbol v)) (string->symbol (kind t))))

;; literal : NUMBER unit? | LONG | STRING | BOOL | DATE | DATETIME | TIME | "{" "}"
(define literal-kinds '(NUMBER LONG STRING BOOL DATE DATETIME TIME))
(define (literal c)
  (unless (or (memq (peek-kind c) literal-kinds) (equal? (peek-kind c) "{")) (refuse c))
  (define t (next! c))
  (define v (token-struct-val t))
  (case (kind t)
    [(NUMBER)
     (define n (if (regexp-match? #rx"[.]" v) (dec-lit v) (string->number v)))
     (case (peek-kind c)
       [(IDENTIFIER) (fp-lit (qty-lit n (symbol->string (token-struct-val (next! c)))))]
       [(STRING) (fp-lit (qty-lit n (token-struct-val (next! c))))]
       [else (fp-lit n)])]
    [(LONG) (fp-lit v)]
    [(STRING) (fp-lit v)]
    [(BOOL) (fp-lit v)]
    [(DATE DATETIME TIME) (fp-lit v)]
    [else (expect! c "}") (fp-lit 'empty)]))

(module+ test
  (require rackunit (only-in brag/support token))
  ;; tokens by hand: (kind value) pairs
  (define (toks . kvs) (for/list ([kv (in-list kvs)]) (token (car kv) (cdr kv))))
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
  (check-equal? (descend-program (toks (cons 'NUMBER "4") (id "days"))) (list (fp-lit (qty-lit 4 "days"))))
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
