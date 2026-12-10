#lang racket/base

;;; ir/lower.rkt — the FHIRPath AST lowered to the Core IR (fhir/ir/ast): a pass from fhirpath's
;;; AST (parser/ast.rkt) to the level `core`, then ir/address (core -> core, addressed).
;;;
;;; A FHIRPath expression is an expr-program over four names, FHIRPath's registers:
;;;   $focus  the input collection a bare path navigates (`name` is (nav (var $focus) …))
;;;   $this $index $total   as FHIRPath defines them
;;; An ir-each binds $this to each item and makes the item the focus (and $index its position);
;;; an ir-aggregate binds $total. Every other variable of FHIRPath is a scope's (defineVariable,
;;; %name), kept by the environment, not the IR.
;;;
;;; What each AST node becomes, in the evaluators' order of evaluation (the error rule):
;;;   literal            (lit L T)     a decimal keeps its lexeme, a quantity its unit, a temporal its text
;;;   $this $index $total (var …)      any other variable: fp.fail, as the walker raises
;;;   %name              (ext name)
;;;   path step          (nav source Step): (step-field k many? T) where the focus's type T is known
;;;                      and has the element, (step-choice n T keys) where it is a choice element of
;;;                      that type, else (step-dyn n)
;;;   t[i]               (call fp.op.index t i)          -x, +x  (call fp.op.neg|pos x)
;;;   x is T, x as T     (call fp.op.is|as x (lit T))
;;;   l and r, l or r    (lazy-call fp.op.and|or l r)    a | b   (call fp.op.union (let () a') (let () b'))
;;;                      with a' and b' the operands as eval.rkt's `union-branch` rewrites them
;;;   l op r             (call fp.op.<op> l r)
;;;   f(args) of s       where/select/all/exists(c)/repeat/repeatAll: (each Kind s $this c), a test's
;;;                      c as (call fp.is-true c) (the truth rule: the language's truth op, fhirpath-dialect);
;;;                      sort(keys): (sort s ((key . asc|desc) …)); aggregate(b [, i]):
;;;                      (aggregate s $total b i); ofType/is/as(T): (call fp.<f> s (lit T)), T
;;;                      the type specifier read now (#f when the argument is none: it raises when it
;;;                      runs); children()/descendants(): (nav s (children)|(descendants));
;;;                      a lazy function (iif coalesce defineVariable trace exists()): (lazy-call
;;;                      fp.<f> s args…); an eager one: (call fp.<f> s (let () arg) …), each argument
;;;                      in a scope of its own; a call the language refuses (no such function, a wrong
;;;                      number of arguments): (call fp.fail s (lit kind) (lit message))
;;;   T { e: v … }       (new T ((e . v) …))
;;; The FHIRPath AST carries no source positions, so every Loc is #f.
;;; Lowering never raises: what the evaluators would refuse becomes code that raises when it runs.
;;;
;;; The type a step is resolved against is the focus's, inferred from the root type given (the
;;; resource's, when the expression runs over one): through steps, the functions that keep their
;;; subject's items, ofType/as, and into a loop's body (its items' type). Where it is not known the
;;; step is dynamic. A resolved step navigates exactly as a dynamic one does (ir/input.rkt).

(require racket/match racket/list
         fhir/ir/ast
         (only-in (submod fhir/ir/address unchecked) address-program)
         "../parser/ast.rkt"
         (only-in (submod "../analyze.rkt" unchecked) union-branch)
         (only-in (submod "../functions.rkt" unchecked) fn fn-lazy? function-entry call-problem)
         (only-in (submod "../navigate.rkt" unchecked) all-schema-fields choice-members-for)
         (only-in (submod "../types.rkt" unchecked) fhir-ancestors)
         (only-in fhir/model/registry type-schema-of)
         (only-in fhir/model/schema schema-field-name schema-field-max schema-field-choice-base
                  schema-field-ftype ftype-tag ftype-type-name)
         "catalogue.rkt")

(provide lower-program lower-expr fhirpath-params step-for same-type-functions known-type specifier-type literal-type)

;; fhirpath-params : the names an expression is evaluated with
(define fhirpath-params '($focus $this $index $total))

;; lower-program : ast Symbol|#f -> Program   the expression over a focus of this type (#f: not
;; known), addressed
(define (lower-program ast root-type)
  (address-program (expr-program fhirpath-params (ty-coll 'Any) (lower-expr ast root-type))))

;; lower-expr : ast Symbol|#f -> Expr
(define (lower-expr ast root-type)
  (define-values (x _t) (lower ast root-type root-type))
  x)

;; ---- small builders -----------------------------------------------------------------------------
(define (focus) (ir-var '$focus #f #f))
(define (lit v) (ir-lit v (literal-type v) #f))
(define (call op . operands) (ir-call op operands #f))
(define (scope x) (ir-let '() x #f))
;; fail : (listof Expr) Symbol String -> Expr   the operands evaluated, then the error
(define (fail operands kind message) (ir-call 'fp.fail (append operands (list (lit kind) (lit message))) #f))

;; ---- the pass ------------------------------------------------------------------------------------
;; lower : ast Type Type -> (values Expr Type)   the node with the focus's and $this's types (a
;; Symbol or #f); answers the expression and the type of its items (or #f)
(define (lower ast T this-T)
  (match ast
    [(fp-lit v) (values (lit (ir-literal v)) #f)]
    [(fp-var '$this) (values (ir-var '$this #f #f) this-T)]
    [(fp-var (and k (or '$index '$total))) (values (ir-var k #f #f) #f)]
    [(fp-var k) (values (fail '() 'semantic (format "unknown variable ~a" k)) #f)]
    [(fp-extern name) (values (ir-ext (string->symbol name) #f) #f)]
    [(fp-invoke target name)
     (define-values (src S) (if target (lower target T this-T) (values (focus) T)))
     (define-values (st type) (step-for name S))
     (values (ir-nav src st #f) type)]
    [(fp-index target idx)
     (define-values (t S) (lower target T this-T))
     (define-values (i _) (lower idx T this-T))
     (values (call 'fp.op.index t i) S)]
    [(fp-unop op operand)
     (define-values (x _) (lower operand T this-T))
     (values (case op
               [(-) (call 'fp.op.neg x)]
               [(+) (call 'fp.op.pos x)]
               [else (fail (list x) 'semantic (format "unknown operator ~a" op))])
             #f)]
    [(fp-typeop op operand type)
     (define-values (x _) (lower operand T this-T))
     (values (call (if (eq? op 'is) 'fp.op.is 'fp.op.as) x (lit type)) (and (eq? op 'as) (specifier-type type)))]
    [(fp-binop op l r) (values (lower-binop op l r T this-T) #f)]
    [(fp-call target name args) (lower-call target name args T this-T)]
    [(fp-new type elements)
     (values (ir-new type (for/list ([el (in-list elements)])
                            (define-values (v _) (lower (cdr el) T this-T))
                            (cons (car el) v))
                     #f)
             #f)]
    [(fp-desc _) (values (fail '() 'semantic "desc qualifies a key of sort(), and only there") #f)]
    [_ (values (fail '() 'semantic (format "cannot evaluate ~s" ast)) #f)]))

;; lower-binop : Symbol ast ast Type Type -> Expr
(define (lower-binop op l r T this-T)
  (define (sub a) (let-values ([(x _) (lower a T this-T)]) x))
  (case op
    [(and or) (ir-lazy-call (operator-id op) (list (sub l) (sub r)) #f)]
    ;; each operand in a scope of its own; one rooted at a resource type selects the input of it
    [(union) (call 'fp.op.union (scope (sub (union-branch l))) (scope (sub (union-branch r))))]
    [else (if (memq op binary-operators)
              (call (operator-id op) (sub l) (sub r))
              (fail (list (sub l) (sub r)) 'semantic (format "unknown operator ~a" op)))]))

;; lower-call : ast|#f Symbol (listof ast) Type Type -> (values Expr Type)
(define (lower-call target name args T this-T)
  (define-values (s S) (if target (lower target T this-T) (values (focus) T)))
  (define (in-focus a) (let-values ([(x _) (lower a T this-T)]) x))    ; against the call's focus
  (define (per-item a) (let-values ([(x _) (lower a S S)]) x))          ; against each item
  (define (unknown a) (let-values ([(x _) (lower a #f #f)]) x))         ; where a lazy function says
  (define problem (call-problem name (length args)))
  (cond
    [problem (values (fail (list s) 'semantic problem) #f)]
    [else
     (match* (name args)
       [((or 'where 'select 'all 'exists) (list c))
        (define kind (case name [(where) 'filter] [(select) 'map] [else name]))
        ;; a test's body is a call of the truth operation (the truth rule: fhir/ir/ast)
        (values (ir-each kind s '$this (if (memq kind test-kinds) (call truth-op (per-item c)) (per-item c)) #f)
                (and (eq? name 'where) S))]
       [('repeat (list c)) (values (ir-each 'repeat s '$this (unknown c) #f) #f)]
       [('repeatAll (list c)) (values (ir-each 'repeat-all s '$this (unknown c) #f) #f)]
       [('sort keys)
        (values (ir-sort s (for/list ([k (in-list keys)])
                             (match k
                               [(fp-desc inner) (cons (per-item inner) 'desc)]
                               [(fp-unop '- inner) (cons (per-item inner) 'desc)]
                               [_ (cons (per-item k) 'asc)]))
                         #f)
                S)]
       [('aggregate (list body init ...))
        (define-values (i _) (if (pair? init) (lower (car init) S this-T) (values #f #f)))
        (values (ir-aggregate s '$total (per-item body) i #f) #f)]
       [((or 'ofType 'is 'as) (list a))
        (define t (type-of-specifier a))
        (values (call (function-id name) s (lit t)) (and (not (eq? name 'is)) t (specifier-type t)))]
       [('children '()) (values (ir-nav s (step-children) #f) #f)]
       [('descendants '()) (values (ir-nav s (step-descendants) #f) #f)]
       [(_ _)
        (define lazy? (fn-lazy? (function-entry name)))
        (values (if lazy?
                    (ir-lazy-call (function-id name) (cons s (map unknown args)) #f)
                    (ir-call (function-id name) (cons s (for/list ([a (in-list args)]) (scope (in-focus a)))) #f))
                (and (memq name same-type-functions) S))])]))

;; same-type-functions : those whose items are the subject's (the type flows through them)
(define same-type-functions '(first last tail single skip take distinct intersect exclude trace))

;; type-of-specifier : ast -> Symbol | #f   a type-specifier argument (Quantity, System.Decimal), or
;; #f when the argument is none (functions.rkt's ast->type)
(define (type-of-specifier a)
  (match a
    [(fp-invoke #f name) name]
    [(fp-invoke target name)
     (define t (type-of-specifier target))
     (and t (string->symbol (string-append (symbol->string t) "." (symbol->string name))))]
    [_ #f]))

;; known-type : Symbol -> Symbol | #f   a type a step may be resolved against: one with a schema
(define (known-type t) (and (symbol? t) (type-schema-of t) t))

;; specifier-type : Symbol -> Symbol | #f   the type the items of ofType(T)/as(T) are known to be: T when
;; it has a schema and names no System type too — an unqualified `Quantity` keeps System quantities as
;; well as FHIR ones (types.rkt: FHIR first, then System), so their items are not all FHIR Quantities.
;; Found when every typed node was held to its items (tests/evaluator-harness.rkt `check-step-types`,
;; 2026-12-10): `(5 days as Quantity)` was said to hold FHIR Quantities
(define system-names '(Boolean Integer Long Decimal String Date DateTime Time Quantity SimpleTypeInfo))
(define (specifier-type t) (and (symbol? t) (not (memq t system-names)) (known-type t)))

;; step-for : Symbol Type -> (values Step Type)   the step `name` from a focus of type S
(define (step-for name S)
  (cond
    [(not (and S (type-schema-of S))) (values (step-dyn name) #f)]
    ;; the type's own name, or an ancestor resource type's: the focus itself (navigate's 'self)
    [(or (eq? name S) (and (memq name (fhir-ancestors S)) (memq 'Resource (fhir-ancestors name))))
     (values (step-dyn name) S)]
    [(for/first ([f (in-list (all-schema-fields S))]
                 #:when (and (eq? (schema-field-name f) name) (not (schema-field-choice-base f))))
       f)
     => (lambda (f)
          (define ft (schema-field-ftype f))
          (values (step-field name (not (eqv? (schema-field-max f) 1)) S)
                  (and (eq? (ftype-tag ft) 'type) (known-type (ftype-type-name ft)))))]
    [(pair? (choice-members-for S name)) (values (step-choice name S (choice-members-for S name)) #f)]
    [else (values (step-dyn name) #f)]))

;; ---- literals ---------------------------------------------------------------------------------
;; ir-literal : AST literal -> Literal
(define (ir-literal v)
  (cond [(dec-lit? v) (lit-decimal (dec-lit-lexeme v))]
        [(long-lit? v) (lit-long (long-lit-digits v))]
        [(qty-lit? v) (lit-quantity (let ([n (qty-lit-number v)]) (if (dec-lit? n) (lit-decimal (dec-lit-lexeme n)) n))
                                    (qty-lit-unit v))]
        [(date-lit? v) (lit-date (date-lit-str v))]
        [(datetime-lit? v) (lit-datetime (datetime-lit-str v))]
        [(time-lit? v) (lit-time (time-lit-str v))]
        [else v]))

;; literal-type : Literal -> Type
(define (literal-type v)
  (cond [(exact-integer? v) (ty-system 'Integer)]
        [(string? v) (ty-system 'String)]
        [(boolean? v) (ty-system 'Boolean)]
        [(lit-decimal? v) (ty-system 'Decimal)]
        [(lit-long? v) (ty-system 'Long)]
        [(lit-quantity? v) (ty-system 'Quantity)]
        [(lit-date? v) (ty-system 'Date)]
        [(lit-datetime? v) (ty-system 'DateTime)]
        [(lit-time? v) (ty-system 'Time)]
        [else 'Any]))

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fhir/ir/check verify) (only-in fhir/ir/schema-check fhir-step-problem) (only-in fhir/ir/print ir->sexp)
           (only-in "../parser/parse.rkt" parse-fhirpath))
  (define (sexp text [type #f]) (match (ir->sexp (lower-program (parse-fhirpath text) type)) [(list 'expr-program _ _ e) e]))
  (define (ok? text [type #f]) (null? (verify (lower-program (parse-fhirpath text) type) #:addressed? #t
                                              #:dialect fhirpath-dialect #:step-check fhir-step-problem)))
  ;; paths: dynamic without a type, resolved with one (a choice element by its members)
  (check-equal? (sexp "name.given") '(nav (nav (var $focus 0 0) (dyn name)) (dyn given)))
  (check-equal? (sexp "name.given" 'Patient) '(nav (nav (var $focus 0 0) (field name many Patient)) (field given many HumanName)))
  (check-equal? (sexp "Patient.gender" 'Patient) '(nav (nav (var $focus 0 0) (dyn Patient)) (field gender Patient)))
  (check-match (sexp "value" 'Observation) `(nav (var $focus 0 0) (choice value Observation ,(? pair?))))
  ;; loops bind $this; a function's arguments are each in a scope of their own
  (check-equal? (sexp "name.where(use = 'official')" 'Patient)
                '(each filter (nav (var $focus 0 0) (field name many Patient)) $this
                       (call fp.is-true (call fp.op.= (nav (var $focus 1 0) (field use HumanName)) (lit "official" (system String))))))
  (check-equal? (sexp "substring(1, 2)")
                '(call fp.substring (var $focus 0 0) (let () (lit 1 (system Integer))) (let () (lit 2 (system Integer)))))
  (check-equal? (sexp "a and b") '(lazy-call fp.op.and (nav (var $focus 0 0) (dyn a)) (nav (var $focus 0 0) (dyn b))))
  (check-equal? (sexp "x.ofType(Quantity)") '(call fp.ofType (nav (var $focus 0 0) (dyn x)) (lit 'Quantity)))
  (check-equal? (sexp "x.ofType(1)") '(call fp.ofType (nav (var $focus 0 0) (dyn x)) (lit #f (system Boolean))))
  (check-equal? (sexp "sort($this desc, -a)") '(sort (var $focus 0 0) ((var $this 0 1) desc) ((nav (var $focus 0 0) (dyn a)) desc)))
  (check-equal? (sexp "1.50 'mg'") '(lit (quantity (decimal "1.50") "mg") (system Quantity)))
  ;; a union's operand rooted at a resource type selects it
  (check-equal? (sexp "Patient.name | Practitioner.name" 'Patient)
                '(call fp.op.union (let () (nav (call fp.ofType (var $focus 1 0) (lit 'Patient)) (field name many Patient)))
                       (let () (nav (call fp.ofType (var $focus 1 0) (lit 'Practitioner)) (field name many Practitioner)))))
  ;; what the language refuses raises when it runs
  (check-equal? (sexp "nope(1)") '(call fp.fail (var $focus 0 0) (lit 'semantic) (lit "unknown function nope()" (system String))))
  (check-equal? (sexp "first(1)") '(call fp.fail (var $focus 0 0) (lit 'semantic) (lit "first() arity: got 1 args" (system String))))
  ;; every lowered program is well formed and addressed
  (for ([text '("name.where(given.exists()).select(family | given)" "aggregate($this + $total, 0)"
                "iif(a, b, c).defineVariable('v', 1).select(%v)" "Coding { system: 'x', code: 'y' }"
                "children().descendants()[0] is string" "repeat(item).linkId" "(1 + 2) * -3 div 4")])
    (check-true (ok? text 'Patient) text)
    (check-true (ok? text) text)))
