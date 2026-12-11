#lang racket/base

;;; generated-test.rkt — generated expressions evaluated by every evaluator (grammar-based random
;;; testing, as Csmith and QuickCheck generate programs; Yang et al. 2011, Claessen & Hughes 2000),
;;; each difference shrunk to a small expression and input (delta debugging, Zeller & Hildebrandt
;;; 2002: fhir/ir/harness `shrink`).
;;;
;;; The published material (evaluator-test.rkt) is what guides write; generated expressions reach
;;; combinations no guide uses. Expressions are generated as FHIRPath ASTs over US Core's examples
;;; (R4), WELL SCOPED ($this and $index inside a loop, $total inside aggregate(), defineVariable's
;;; names after it) and MOSTLY WELL TYPED: paths are drawn from the schema of the type in focus
;;; (an element, a choice element, an element of the element's type), functions from functions.rkt's
;;; catalogue with their arities right and arguments of the kinds they take, literals of every
;;; kind, unions, operators, and where/select/exists/all/repeat/aggregate/sort/iif/defineVariable
;;; nested. Each is printed and parsed back (so it is an AST the parser makes), then evaluated by
;;; every arm of evaluator-harness.rkt (the walker the reference) with no static pass and with the
;;; lenient one, whole outcomes compared — values, and the message of what was raised — and the
;;; program it lowers to verified (typed and erased). A difference is shrunk: the expression by
;;; replacing a node with one of its parts or a smaller literal, the resource by dropping elements,
;;; while the difference stays; the smallest is printed as text and JSON.
;;;
;;; Each typed lowering is also run with its steps guarded (evaluator-harness.rkt `check-step-types`):
;;; the type a step names is the type of every item that reaches it.
;;;
;;; GENERATED_COUNT sets how many expressions (default 5000; seeded, so a failure repeats);
;;; GENERATED_SEED another seed.

(require rackunit racket/list racket/match racket/string
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/model/node fhir? fhir-type)
         (only-in fhir/model/schema schema-field-name schema-field-choice-base schema-field-ftype
                  ftype-tag ftype-type-name)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value)
         (only-in fhir/ir/harness shrink)
         (only-in (submod "../navigate.rkt" unchecked) all-schema-fields)
         (only-in (submod "../functions.rkt" unchecked) function-names function-entry fn-min fn-max)
         "../parser/ast.rkt"
         (only-in "../parser/parse.rkt" parse-fhirpath)
         (only-in "../print.rkt" fhirpath->string)
         "material.rkt" "evaluator-harness.rkt")

(define count* (let ([v (getenv "GENERATED_COUNT")]) (or (and v (string->number v)) 5000)))
(define rng (make-pseudo-random-generator))
(parameterize ([current-pseudo-random-generator rng])
  (random-seed (let ([v (getenv "GENERATED_SEED")]) (or (and v (string->number v)) 20261210))))
(define (rand n) (random n rng))
(define (pick xs) (list-ref xs (rand (length xs))))
(define (chance p) (< (rand 100) p))

;; ---- the generator ----------------------------------------------------------------------------
;; A Ctx is (ctx Type This Loop? Total? Vars): the focus's type (a Symbol, or #f), $this's, whether
;; $this/$index are bound (inside a loop), $total (inside aggregate), the defineVariable names in scope
(struct ctx (type this loop? total? vars))

;; fields : Symbol|#f -> (listof (cons Name Type|#f))   the elements of a type (a choice by its base)
(define (fields type)
  (if type
      (remove-duplicates
       (for/list ([f (in-list (all-schema-fields type))])
         (define ft (schema-field-ftype f))
         (if (schema-field-choice-base f)
             (cons (schema-field-choice-base f) #f)
             (cons (schema-field-name f) (and (eq? (ftype-tag ft) 'type) (ftype-type-name ft)))))
       #:key car)
      '()))
(define common-names '(id extension url value code system display text coding given family status subject reference use))

;; gen-path : Ctx Natural -> (values ast Type|#f)   a path from the focus, one to three steps
(define (gen-path c depth)
  (let loop ([ast #f] [type (ctx-type c)] [n (add1 (rand 3))])
    (define fs (fields type))
    (define step (if (and (pair? fs) (chance 90)) (pick fs) (cons (pick common-names) #f)))
    (define next (fp-invoke ast (car step)))
    (if (or (= n 1) (not (cdr step))) (values next (cdr step)) (loop next (cdr step) (sub1 n)))))

(define literals
  (list (fp-lit 1) (fp-lit 0) (fp-lit -2) (fp-lit "a") (fp-lit "") (fp-lit "final") (fp-lit #t) (fp-lit #f)
        (fp-lit 'empty) (fp-lit (dec-lit "1.5")) (fp-lit (dec-lit "0.0")) (fp-lit (long-lit "7"))
        (fp-lit (date-lit "2020-01")) (fp-lit (datetime-lit "2014-01-25T14:30:00Z")) (fp-lit (time-lit "12:00"))
        (fp-lit (qty-lit 4 "mg")) (fp-lit (qty-lit 5 "days"))
        (fp-lit (date-lit "2019-02-29"))))       ; no date: it raises when it is evaluated
(define type-names '(Quantity string Coding Patient Resource CodeableConcept integer boolean dateTime System.String FHIR.Reference))

;; one-arg / no-arg functions by what they take, so most calls are well typed
(define plain-functions '(first last tail count empty exists distinct isDistinct not single children hasValue getValue
                          toString convertsToString toInteger convertsToInteger toDecimal toBoolean toDate toDateTime
                          length upper lower trim toChars abs ceiling floor truncate type allTrue anyTrue allFalse anyFalse
                          sum min max avg lowBoundary highBoundary precision descendants))
(define (gen-call c depth subject S)
  (define (arg) (gen-expr c (sub1 depth)))
  (define (crit) (gen-test (ctx S S #t (ctx-total? c) (ctx-vars c)) (sub1 depth)))
  (define (proj) (gen-expr (ctx S S #t (ctx-total? c) (ctx-vars c)) (sub1 depth)))
  (case (rand 22)
    [(0 1 2) (values (fp-call subject 'where (list (crit))) S)]
    [(3 4) (values (fp-call subject 'select (list (proj))) #f)]
    [(5) (values (fp-call subject 'exists (if (chance 50) '() (list (crit)))) #f)]
    [(6) (values (fp-call subject 'all (list (crit))) #f)]
    [(7) (values (fp-call subject 'repeat (list (if (chance 50) (fp-call #f 'children '()) (fp-invoke #f (pick common-names))))) #f)]
    [(8) (values (fp-call subject 'aggregate
                          (cons (fp-binop (pick '(+ &)) (fp-var (pick '($this $this $index))) (fp-var '$total))
                                (case (rand 5)
                                  [(0 1) (list (pick literals))]
                                  ;; an initial value read from the subject's items, or by a name of the call's focus
                                  [(2) (list (let-values ([(p _) (gen-path (ctx S S #f (ctx-total? c) (ctx-vars c)) 0)]) p))]
                                  [(3) (list (let-values ([(p _) (gen-path c 0)]) p))]
                                  [else '()])))
                 #f)]
    [(9) (values (fp-call subject 'sort (for/list ([_ (in-range (rand 3))]) (let ([k (proj)]) (if (chance 40) (fp-desc k) k)))) S)]
    [(10) (values (fp-call subject 'iif (list (gen-test c (sub1 depth)) (arg) (arg))) #f)]
    [(11) (values (fp-call subject 'ofType (list (fp-invoke #f (pick type-names)))) #f)]
    [(12) (values (fp-call subject (pick '(skip take)) (list (fp-lit (rand 3)))) S)]
    [(13) (values (fp-call subject (pick '(union combine intersect exclude)) (list (arg))) #f)]
    [(14) (values (fp-call subject (pick '(substring startsWith endsWith contains indexOf matches replace split))
                           (case (rand 3) [(0) (list (fp-lit (rand 3)))] [(1) (list (fp-lit "a"))] [else (list (fp-lit "a") (fp-lit "b"))]))
                  #f)]
    [(15) (values (fp-call subject 'trace (list (fp-lit "t"))) S)]
    [(16) (values (fp-call subject 'defineVariable (list (fp-lit (pick '("v" "w"))) (arg))) S)]
    [(17) (values (fp-call subject 'coalesce (list (arg) (arg))) #f)]
    [(18) ;; any function of the catalogue, its arity right, arguments from what is around
     (define name (pick (function-names)))
     (define f (function-entry name))
     (define n (min 2 (+ (fn-min f) (rand (add1 (- (min (fn-max f) 2) (fn-min f)))))))
     (values (fp-call subject name (for/list ([_ (in-range n)]) (if (chance 50) (pick literals) (arg)))) #f)]
    [else (values (fp-call subject (pick plain-functions) '()) (and (chance 50) S))]))

;; gen-test : Ctx Natural -> ast   an expression meant to answer a Boolean
(define (gen-test c depth)
  (if (<= depth 0)
      (pick (list (fp-lit #t) (fp-lit #f) (fp-call (let-values ([(p _) (gen-path c 0)]) p) 'exists '())))
      (case (rand 7)
        [(0) (fp-binop (pick '(and or xor implies)) (gen-test c (sub1 depth)) (gen-test c (sub1 depth)))]
        [(1) (fp-binop (pick '(= != ~ !~ < > <= >=)) (gen-expr c (sub1 depth)) (gen-expr c (sub1 depth)))]
        [(2) (fp-typeop 'is (gen-expr c (sub1 depth)) (pick type-names))]
        [(3) (fp-call (gen-expr c (sub1 depth)) (pick '(exists empty hasValue not)) '())]
        [(4) (fp-binop (pick '(in contains)) (gen-expr c (sub1 depth)) (gen-expr c (sub1 depth)))]
        [else (let-values ([(p _) (gen-path c depth)]) (fp-call p 'exists '()))])))

;; union-operand : Ctx Natural -> ast   an operand of `|`: often a path rooted at a resource type,
;; the focus's own or another (FHIR writes one search parameter for several types so: the operand
;; rooted at another type selects nothing)
(define (union-operand c depth)
  (if (and (ctx-type c) (chance 40))
      (let-values ([(p _) (gen-path (ctx (ctx-type c) (ctx-this c) (ctx-loop? c) (ctx-total? c) (ctx-vars c)) depth)])
        (root-at (pick (list (ctx-type c) (ctx-type c) 'Patient 'Observation 'Practitioner 'Resource)) p))
      (gen-expr c (sub1 depth))))
;; root-at : Symbol ast -> ast   the path with a type name as its first step
(define (root-at type p)
  (match p
    [(fp-invoke #f name) (fp-invoke (fp-invoke #f type) name)]
    [(fp-invoke t name) (fp-invoke (root-at type t) name)]
    [_ p]))

;; then-steps : (values ast Type|#f) Type|#f -> (values ast Type|#f)   sometimes a step or two after a
;; call, named from what the call answers or else from its subject's type (`name.select(use).given`:
;; a name the items may not have, which is how a type a lowering wrongly claims would show)
(define-syntax-rule (then-steps call S)
  (let-values ([(x T) call])
    (if (chance 35)
        (let loop ([x x] [type (or T S)] [n (add1 (rand 2))])
          (define fs (fields type))
          (define step (if (pair? fs) (pick fs) (cons (pick common-names) #f)))
          (define next (fp-invoke x (car step)))
          (if (or (= n 1) (not (cdr step))) (values next (cdr step)) (loop next (cdr step) (sub1 n))))
        (values x T))))

;; gen-expr : Ctx Natural -> ast
(define (gen-expr c depth)
  (define-values (x _t) (gen c depth))
  x)
(define (gen c depth)
  (cond
    [(or (<= depth 0) (chance 15))
     (case (rand 6)
       [(0 1) (values (pick literals) #f)]
       [(2) (values (cond [(and (ctx-total? c) (chance 50)) (fp-var '$total)]
                          [(and (ctx-loop? c) (chance 70)) (fp-var (pick '($this $this $index)))]
                          [(pair? (ctx-vars c)) (fp-extern (pick (ctx-vars c)))]
                          [else (fp-extern (pick '("resource" "context" "rootResource" "ucum")))])
                    (and (ctx-loop? c) (ctx-this c)))]
       [else (gen-path c depth)])]
    [else
     (case (rand 10)
       [(0 1 2) (let-values ([(p T) (gen-path c depth)])
                  (if (chance 70) (then-steps (gen-call c depth p T) T) (values p T)))]
       [(3) (let-values ([(s S) (gen c (sub1 depth))]) (then-steps (gen-call c depth s S) S))]
       [(4) (values (fp-binop (pick '(+ - * / div mod &)) (gen-expr c (sub1 depth)) (gen-expr c (sub1 depth))) #f)]
       [(5) (values (fp-binop 'union (union-operand c depth) (union-operand c depth)) #f)]
       [(6) (values (fp-index (gen-expr c (sub1 depth)) (fp-lit (rand 3))) #f)]
       [(7) (values (if (chance 50) (fp-typeop 'as (gen-expr c (sub1 depth)) (pick type-names)) (fp-unop '- (gen-expr c (sub1 depth)))) #f)]
       [(8) (gen-selector c depth)]
       [else (values (gen-test c depth) #f)])]))

;; gen-selector : Ctx Natural -> (values ast Type|#f)   an instance selector (FHIRPath 3.0.0): a type,
;; elements it has (now and then one it lacks, or none), values generated or literal. It reads its
;; input (of none nothing, of several an error), so it is often put after a step or over a union.
(define selector-types '(Coding Identifier Period CodeableConcept HumanName code string System.Quantity))
(define (gen-selector c depth)
  (define type (pick selector-types))
  (define names (case type
                  [(Coding) '(system code display version)] [(Identifier) '(system value use type period)]
                  [(Period) '(start end)] [(CodeableConcept) '(coding text)] [(HumanName) '(family given use)]
                  [(code string) '(value)] [else '(value unit)]))
  (define elements
    (for/list ([i (in-range (rand 3))])
      (cons (if (chance 10) 'bogus (pick names))
            (if (chance 60) (pick literals) (gen-expr c (sub1 depth))))))
  (define sel (fp-new type (remove-duplicates elements #:key car)))
  (values (case (rand 4)
            [(0) (fp-call (fp-invoke #f (pick '(name telecom identifier))) 'select (list sel))]   ; once an item
            [(1) (fp-call (fp-binop 'union (fp-lit 1) (fp-lit 2)) 'select (list sel))]          ; two items: each
            [else sel])
          (and (memq type '(Coding Identifier Period CodeableConcept HumanName)) type)))

;; ---- the material -----------------------------------------------------------------------------
(define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))
(define pairs (if us-core (examples+json us-core) '()))

;; canonical : ast -> ast | #f   the AST the parser makes of its text (#f: the text is no FHIRPath)
(define (canonical ast)
  (with-handlers ([exn:fail? (lambda (_) #f)]) (parse-fhirpath (fhirpath->string ast))))

;; arms : the evaluators compared, the walker first
(define gen-arms (append '(tree compiled procedure ir-tree ir-closure ir-tree-procedure ir-closure-procedure
                           ir-closure-sink ir-tree-erased ir-closure-erased)
                         chez-arms opt-arms))

;; outcomes-differ : ast Node check -> (or/c #f (list Arm Outcome Outcome))
(define (outcomes-differ ast node check)
  (define j (list ast (list node) (hash) check))
  ;; an expression that reads the clock (now(), timeOfDay(): to the second) can meet a second's
  ;; tick between two arms: it is asked again, and differs only when every one of three tries does
  (define tries (if (reads-clock? ast) 3 1))
  (let try ([k 1])
    (define ref (run-arm 'tree j))
    (define d (for/or ([arm (in-list (cdr gen-arms))])
                (define got (run-arm arm j))
                (and (not (equal? ref got)) (list arm ref got))))
    (if (and d (< k tries)) (try (add1 k)) d)))
;; reads-clock? : ast -> Boolean   a call of now(), today() or timeOfDay() anywhere in it
(define (reads-clock? x)
  (or (match x [(fp-call _ (or 'now 'today 'timeOfDay) _) #t] [_ #f])
      (ormap reads-clock? (ast-parts x))))

;; ---- shrinking --------------------------------------------------------------------------------
;; ast-parts : ast -> (listof ast)   the expressions directly inside a node
(define (ast-parts x)
  (match x
    [(fp-invoke t _) (if t (list t) '())]
    [(fp-call t _ args) (append (if t (list t) '()) (map (lambda (a) (if (fp-desc? a) (fp-desc-key a) a)) args))]
    [(fp-index t i) (list t i)]
    [(fp-binop _ l r) (list l r)]
    [(fp-unop _ o) (list o)]
    [(fp-typeop _ o _) (list o)]
    [(fp-new _ els) (map cdr els)]
    [_ '()]))
;; ast-candidates : ast -> (listof ast)   one node made smaller: replaced by one of its parts, by
;; {} or 1, an argument dropped, a call's or a step's target dropped — at the root, then inside
(define (ast-candidates x)
  (append
   (ast-parts x)
   (if (equal? x (fp-lit 'empty)) '() (list (fp-lit 'empty)))
   (if (fp-lit? x) '() (list (fp-lit 1)))
   (match x
     [(fp-call t name args)
      (append (for/list ([i (in-range (length args))]) (fp-call t name (append (take args i) (drop args (add1 i)))))
              (if t (list (fp-call #f name args)) '()))]
     [(fp-invoke (? values) name) (list (fp-invoke #f name))]
     [_ '()])
   (inside x)))
;; inside : ast -> (listof ast)   x with one of its parts made smaller
(define (inside x)
  (define (each-part rebuild parts)
    (for*/list ([(p i) (in-indexed parts)] [c (in-list (ast-candidates p))])
      (rebuild (list-set parts i c))))
  (match x
    [(fp-invoke (? values t) name) (each-part (lambda (ps) (fp-invoke (car ps) name)) (list t))]
    [(fp-call t name args)
     (define targets (if t (list t) '()))
     (each-part (lambda (ps) (if t (fp-call (car ps) name (cdr ps)) (fp-call #f name ps))) (append targets args))]
    [(fp-index t i) (each-part (lambda (ps) (fp-index (car ps) (cadr ps))) (list t i))]
    [(fp-binop op l r) (each-part (lambda (ps) (fp-binop op (car ps) (cadr ps))) (list l r))]
    [(fp-unop op o) (each-part (lambda (ps) (fp-unop op (car ps))) (list o))]
    [(fp-typeop op o ty) (each-part (lambda (ps) (fp-typeop op (car ps) ty)) (list o))]
    [_ '()]))
(define (in-indexed xs) (in-parallel (in-list xs) (in-naturals)))

;; json-candidates : JSON -> (listof JSON)   the resource with one element dropped (or one list
;; element of it), its type and id kept
(define (json-candidates j)
  (append
   (for/list ([k (in-list (hash-keys j))] #:unless (memq k '(resourceType id))) (hash-remove j k))
   (for*/list ([(k v) (in-hash j)] #:when (and (list? v) (> (length v) 1)) [i (in-range (length v))])
     (hash-set j k (append (take v i) (drop v (add1 i)))))))
(define (node-of json) (let ([r (from-json json #:lenient? #t)]) (and (ok? r) (ok-value r))))

;; shrunk : ast JSON check -> (list ast JSON Difference)   the smallest expression, then resource,
;; that still differ
(define (shrunk ast json check)
  (define (fails? a j) (let ([n (node-of j)]) (and n (outcomes-differ a n check))))
  (define a* (shrink ast (lambda (a) (filter values (map canonical (ast-candidates a)))) (lambda (a) (fails? a json))))
  (define j* (shrink json json-candidates (lambda (j) (fails? a* j))))
  (list a* j* (fails? a* j*)))

;; written : (listof String)   expressions written by hand, run as the generated ones are
(define written
  '("(1 | 2 | 3).aggregate($index + $total, 0)" "(5 | 6).aggregate($total & $index.toString(), '')" "name.aggregate($index + $total, 10)"
    "false and (1 | 2).single()" "true or (1 | 2).single()" "false implies (1 | 2).single()" "{} and (1 | 2).single()"
    "iif(true, 1, (1 | 2).single())" "iif(false, (1 | 2).single(), 2)" "iif({}, (1 | 2).single(), 3)"
    "name.select(use).given" "name.count().given" "name.exists().given" "name.aggregate($total, given)" "name.aggregate($total, gender)"
    "(1 | 2).select($index)" "(3 | 4).where($index = 1)" "(7 | 8).all($index < 2)" "(1 | 2 | 3).sort($this).select($index)"
    "@2019-02-29 | 1" "(1 | 2).first() | @2019-02-29" "Practitioner.name | name" "name | Observation.code"
    "(1 | 2).single().nope()" "(1 | 2).single().first(1)"
    ;; the optimization passes: a fold that would raise, a loop that must not stop early, the Boolean
    ;; rewrites, type tests decided by the types, a scope that defines a name
    "(1 + 2) * 3 = 9" "1 / 0" "1 + 'a'" "{}.first() | 2" "@2019-02-29.exists() and false" "false and @2019-02-29.exists()"
    "name.where(given.single() = 'x').exists()" "name.where(family.exists()).exists()" "name.where(family.exists()).first()"
    "name.where(given.single() = 'x').first()" "name.where(family.exists()).empty()" "name.where(use = 'x')[0]"
    "name.exists(given = 'x')" "(1 | 2).where($this = 2).exists()" "(1 | 2).where($this.single() = 2).first()"
    "active and false" "name.given and false" "true or name.given.single()" "name.given or true"
    "Patient.name.ofType(HumanName)" "name.ofType(Quantity)" "name.ofType(Nonsense)" "name.as(HumanName)" "name.first().as(HumanName)"
    "name.where($this is HumanName)" "name.where($this is Quantity)" "Patient.name | Practitioner.name"
    "name.select(given.defineVariable('g').select(%g))" "(1).defineVariable('v') | %v" "iif(true, 1, (1 | 2).single())"
    "{}.ofType(Coding) is Coding" "name.Element" "name.HumanName" "(1 / 3) * name.count()"
    "(1 | 2 | 3).where($this = 2 or $this = 3).first()" "(1 | 2 | 3).where($this = 2 or $this = 3)[0]"
    "name.where(family.exists() or given.exists()).first()"
    ;; instance selectors read their input: none, one, several (fold once took them for constants)
    "Coding { system: 'http://x', code: 'c' }" "Coding { code: 'c' }.code" "{}.select(Coding { code: 'c' })"
    "(1 | 2).select(Coding { code: 'c' })" "name.select(HumanName { family: 'f' })" "Period {:}"
    "Coding { code: 'a' | 'b' }" "Coding { bogus: 1 }" "Coding { code: {} }" "code { value: 'final' }"
    "System.Quantity { value: 5, unit: 'mg' } = 5 'mg'" "(Coding { code: 'c' } | Coding { code: 'd' }).count()"
    "Coding { code: 'c' }.exists() and false" "name.where(Coding { code: 'c' }.exists()).first()"
    ;; the ceiling's passes: loop invariants kept (two in one loop: a cell each; one that raises,
    ;; first used where it raises), loops over nothing and unions with {}, type-test variants, a
    ;; stopping consumer over a streamed source
    "'final'.where(({} | {}) or ((@2019-02-29 != {}) implies url))"
    "name.where((%resource.id.exists() and %resource.gender.exists()) or given.exists())"
    "name.where(%resource.birthDate.single() > @2000 or family = %resource.name.family.first())"
    "name.where(%resource.id.exists() implies (1 | 2).single() = 1)" "{}.where(%resource.id.exists())"
    "{}.select(name) | name" "name | {}" "{}.exists(given)" "{}.all(given)" "name.ofType(HumanName).given"
    "name.where($this is HumanName).select($this as HumanName).family" "contained.ofType(Patient).exists(id = 'x')"
    "name.given.where($this = 'Amy').first()" "name.given.ofType(string).exists($this = 'x')"))

;; ---- the run ----------------------------------------------------------------------------------
(module+ test
  (cond
    [(null? pairs) (printf "generated-test: skipped (fhir-spec's US Core is not installed)\n")]
    [else
     (define jobs
       (for*/list ([k (in-range count*)]
                   [p (in-value (pick pairs))]
                   [ast (in-value (canonical (gen-expr (ctx (fhir-type (car p)) (fhir-type (car p)) #f #f '()) (+ 1 (rand 4)))))]
                   #:when ast)
         (list ast p (pick '(#f #f #f #f #f lenient lenient strict)))))
     (let ([n (let ([v (getenv "GENERATED_SHOW")]) (and v (string->number v)))])   ; GENERATED_SHOW=n: the first n
       (when n (for ([j (in-list (take jobs (min n (length jobs))))]) (printf "    ~a  over ~a\n" (fhirpath->string (car j)) (fhir-type (car (cadr j)))))))
     (define unverified
       (for*/list ([j (in-list jobs)] [type (list (fhir-type (car (cadr j))) #f)]
                   [ps (in-value (verified (car j) type))] #:when (pair? ps))
         (list (fhirpath->string (car j)) type ps)))
     (define diffs
       (for*/list ([j (in-list jobs)] [d (in-value (outcomes-differ (car j) (car (cadr j)) (caddr j)))] #:when d)
         (cons j d)))
     (define references (for/list ([j (in-list jobs)]) (run-arm 'tree (list (car j) (list (car (cadr j))) (hash) (caddr j)))))
     (define values-answered (count (lambda (o) (eq? 'value (car o))) references))
     (define non-empty (count (lambda (o) (and (eq? 'value (car o)) (pair? (cadr o)))) references))
     (printf "  generated: ~a expressions (of ~a generated) over US Core's examples, ~a arms; ~a answered values (~a of them not empty), ~a raised; ~a differ; ~a programs do not verify\n"
             (length jobs) count* (length gen-arms) values-answered non-empty (- (length jobs) values-answered) (length diffs) (length unverified))
     (for ([u (in-list (take unverified (min 5 (length unverified))))]) (printf "    does not verify: ~s\n" u))
     (for ([d (in-list (take diffs (min 3 (length diffs))))])
       (match-define (list (list ast p check) arm ref got) d)
       (match-define (list a* j* d*) (shrunk ast (cdr p) check))
       (printf "    ~a differs (check ~a)\n      as generated: ~a\n      shrunk: ~a\n      over: ~a\n      tree: ~s\n      ~a: ~s\n"
               arm check (fhirpath->string ast) (fhirpath->string a*) (jsexpr->short j*)
               (and d* (cadr d*)) (and d* (car d*)) (and d* (caddr d*))))
     ;; the types the typed lowerings claim, held to the items that reach each step
     (check-step-types "generated" (for/list ([j (in-list jobs)]) (list (car j) (list (car (cadr j))) (hash) #f)))
     ;; the effects the passes rely on, held to what the programs do
     (check-effects "generated" (for/list ([j (in-list jobs)]) (list (car j) (list (car (cadr j))) (hash) #f)))
     (check-equal? (length unverified) 0 "a generated expression lowers to a program that does not verify")
     ;; written expressions, for what generating reaches too seldom (a mutant of the back ends
     ;; survived each until it was here): $index in a fold, the error rule behind a short circuit,
     ;; a name of the subject's type after a call that changes the type, a call the language
     ;; refuses after a subject that raises (the subject's error comes first)
     (define written-diffs
       (for*/list ([text (in-list written)] [(p k) (in-parallel (in-list pairs) (in-naturals))] #:when (zero? (modulo k 7))
                   [d (in-value (outcomes-differ (parse-fhirpath text) (car p) #f))] #:when d)
         (list text (fhir-type (car p)) d)))
     (printf "  written: ~a expressions over every seventh example, ~a arms; ~a differ\n" (length written) (length gen-arms) (length written-diffs))
     (for ([d (in-list (take written-diffs (min 3 (length written-diffs))))]) (printf "    ~s\n" d))
     (check-equal? (length written-diffs) 0 "an evaluator differs from the walker on a written expression")
     (check-equal? (length diffs) 0 "an evaluator differs from the walker on a generated expression")
     ;; the shrinker: an expression made smaller while a property of it holds (here: its text
     ;; names `given`), and a resource while it still holds a key
     (check-equal? (fhirpath->string (shrink (parse-fhirpath "name.where(given.exists()).given.first() | 'a'")
                                             (lambda (a) (filter values (map canonical (ast-candidates a))))
                                             (lambda (a) (regexp-match? #rx"given" (fhirpath->string a)))))
                   "given")
     (check-equal? (shrink (hasheq 'resourceType "Patient" 'id "p" 'name '(1 2 3) 'gender "x")
                           json-candidates (lambda (j) (pair? (hash-ref j 'name '()))))
                   (hasheq 'resourceType "Patient" 'id "p" 'name '(3)))
     ;; the comparison is not vacuous: a fair share answer values
     (check-true (> values-answered (quotient (length jobs) 3)))]))

(define (jsexpr->short j)
  (local-require json)
  (define s (jsexpr->string j))
  (if (> (string-length s) 400) (string-append (substring s 0 400) "…") s))
