#lang brag

;; FHIRPath grammar (FHIRPath 3.0.0, http://hl7.org/fhirpath/ — tests/vendor/fhirpath.g4), translated
;; to brag. It PUBLISHES what the parser reads; the parser that runs is descent.rkt, written by
;; hand, and tests/descent-test.rkt holds the parser brag builds from this file to it. HL7's own
;; grammar is asked of ANTLR by tests/antlr-test.rkt, which holds its parser to the one in use.
;;
;; brag has no precedence directives, so precedence is a rule cascade — lowest (implies) at the
;; entry, highest (path/index) at the leaves. Punctuation is hidden with `/`; operator-keyword
;; wrappers are spliced with `@` so the operator surfaces inline for lowering. Literal tokens
;; (".", "and", …) and named tokens (NUMBER, STRING, IDENTIFIER, DATE, …) come from the lexer.
;;
;; The g4 is one left-recursive rule whose alternatives are in order of precedence; the parser
;; ANTLR makes of it reads what this cascade reads. Three places where that is not the plain
;; cascade, each as ANTLR reads the g4:
;;   - a polarity sign's operand may be signed again (`- -a`);
;;   - after `is T` / `as T` the test itself goes on as a left operand: with an invocation or an
;;     indexer (`a is T.f()`, `a as T[0]`), with a multiplication and then an addition
;;     (`a is T * 2 + 1` is `((a is T) * 2) + 1`) — the g4's type test takes a type, not an
;;     expression, on its right, so nothing binds what follows more tightly;
;;   - a `.name` after a type's name goes on with the type's name (`a is System.Boolean`) unless a
;;     `(` follows it (`a is T.exists()` is `(a is T).exists()`): the g4 reads `a is T.x` two ways
;;     and ANTLR takes the longer name.
;; Where this grammar is not the g4's:
;;   - `;` between the expressions of a program (the g4 has one expression);
;;   - the calendar words (`year` … `milliseconds`) are names too (`Patient.day`): the g4 makes
;;     them words of a quantity's unit only;
;;   - `sort(…)` is always the g4's sort rule (its keys may say `asc`/`desc`); the g4 also lets it
;;     be an ordinary function of that name, the same call read a second way (ANTLR takes the sort
;;     rule). Everywhere else `sort` is a name like any other, as in the g4.

fp-program          : fp-expr (/";" fp-expr)*

fp-expr             : implies-expr

implies-expr        : or-expr             (@implies-op or-expr)*
or-expr             : and-expr            (@or-op and-expr)*
and-expr            : membership-expr     (@and-op membership-expr)*
membership-expr     : equality-expr       (@membership-op equality-expr)*
equality-expr       : inequality-expr     (@equality-op inequality-expr)*
inequality-expr     : union-expr          (@inequality-op union-expr)*
union-expr          : type-expr           (@union-op type-expr)*
type-expr           : additive-expr       (@type-op type-spec @typed-tails)*
;; what may follow a type test, each applied to all that stands before it
typed-tails         : (typed-first postfix-tail*)? (@multiplicative-op unary-expr)* (@additive-op multiplicative-expr)*
typed-first         : /"." (function-call | special-var) | indexer
additive-expr       : multiplicative-expr (@additive-op multiplicative-expr)*
multiplicative-expr : unary-expr          (@multiplicative-op unary-expr)*
unary-expr          : @polarity-op unary-expr | postfix-expr

postfix-expr        : primary postfix-tail*
postfix-tail        : invocation | indexer
invocation          : /"." (function-call | member | special-var)
indexer             : /"[" fp-expr /"]"

primary             : literal
                    | instance-selector
                    | function-call
                    | member
                    | special-var
                    | external-constant
                    | /"(" fp-expr /")"

function-call       : sort-call | identifier /"(" arg-list? /")"
sort-call           : /"sort" /"(" (sort-key (/"," sort-key)*)? /")"
sort-key            : fp-expr ("asc" | "desc")?
arg-list            : fp-expr (/"," fp-expr)*
member              : name
instance-selector   : qualified-name /"{" (/":" | element-selector (/"," element-selector)*) /"}"
element-selector    : name /":" fp-expr
qualified-name      : name (/"." name)*
special-var         : "$this" | "$index" | "$total"
external-constant   : /"%" (name | STRING)
;; a `.name` with a `(` after it is no part of the type's name (typed-first takes it): nothing that
;; follows a type's name begins with `(`, so the rule needs no lookahead to say so
type-spec           : name (/"." name)*

;; `as`/`is`/`in`/`contains`/`asc`/`desc` and the calendar words are also usable as identifiers
;; (member/function/type names); `sort` too, but for a function's name (sort-call)
identifier          : IDENTIFIER | "as" | "is" | "in" | "contains" | "asc" | "desc" | @calendar-word
name                : @identifier | "sort"

literal             : quantity | LONG | STRING | BOOL | DATE | DATETIME | TIME | "{" "}"
quantity            : NUMBER unit?
;; the g4's unit: dateTimePrecision | pluralDateTimePrecision | STRING — never one of the words
;; that are operators too (`5 is Integer` is a type test and nothing else)
unit                : @calendar-word | STRING
calendar-word       : "year" | "month" | "week" | "day" | "hour" | "minute" | "second" | "millisecond"
                    | "years" | "months" | "weeks" | "days" | "hours" | "minutes" | "seconds" | "milliseconds"

implies-op          : "implies"
and-op              : "and"
union-op            : "|"
or-op               : "or" | "xor"
membership-op       : "in" | "contains"
equality-op         : "=" | "!=" | "~" | "!~"
inequality-op       : "<=" | ">=" | "<" | ">"
polarity-op         : "+" | "-"
additive-op         : "+" | "-" | "&"
multiplicative-op   : "*" | "/" | "div" | "mod"
type-op             : "is" | "as"
