#lang racket/base

;;; traits-test.rkt — the catalogue's traits (ir/catalogue.rkt, fhir/ir/catalogue) held to what the
;;; implementations DO: specification testing of primitives, as QuickCheck tests a function against
;;; the properties it is said to have (Claessen & Hughes 2000). A trait is a claim a later pass will
;;; trust (skip a call whose operand is empty, reorder what cannot raise, split a fold), so each one
;;; an entry declares is a property checked here over many operand tuples.
;;;
;;; The values are what FHIRPath meets: the items HL7's R4 suite and every R4 core and US Core
;;; SearchParameter yield over US Core's examples (every kind of FHIR node and System value, a few
;;; of each), the literals of every kind (edge values among them: 0, -1, '', 32-bit bounds,
;;; dates of every precision, quantities with calendar and UCUM units, Longs), type specifiers,
;;; and whole resources. An operand is a collection drawn from them: empty, one item, two or three
;;; items of one kind or of several. A lazy operation's operands are procedures (a constant
;;; collection, or the focus) evaluated through the evaluator it is handed, as the back ends do.
;;; Everything random comes from one generator with a fixed seed.
;;;
;;; The properties, per entry and per trait it declares:
;;;   propagates empty at i   operand i empty, the others anything: the answer is empty, nothing raised
;;;   cardinality             an operand said to be one-or-raise holding several items, the others
;;;                           singletons: it raises; a result said 'opt holds at most one item
;;;   raises                  an entry that cannot raise raises nothing, whatever it is given; one
;;;                           that may raises only for a cause it names (each cause a predicate over
;;;                           the operands, below), and every raise is FHIRPath's own (exn:fp), never
;;;                           a crash of the host
;;;   order-insensitive       permuting an operand's items permutes the answer (the same bag), or
;;;                           both raise
;;;   monoid                  unit and absorbing elements, associativity and commutativity of the
;;;                           combining operation on samples, and the fold itself split anywhere:
;;;                           f(s1 ++ s2) = combine(f(s1), f(s2))
;;;   pure                    an entry whose only effects are pure / may-raise answers the same twice
;;; A planted wrong trait fails each property (the last checks).

(require rackunit racket/list racket/match racket/port racket/string
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/model/node fhir? fhir-type)
         fhir/ir/catalogue
         (only-in fhir/ir/check dialect-literals)
         (only-in "../ir/catalogue.rkt" implementation-of fhirpath-dialect causes)
         (only-in "../ir/variants.rkt" variant-of)
         (only-in "../environment.rkt" make-env)
         (only-in "../error.rkt" exn:fp?)
         (only-in "../eval.rkt" fp-eval/tree)
         (only-in "../parser/parse.rkt" parse-fhirpath)
         "material.rkt")

(provide check-entry items kind-of)

;; ---- the generator ------------------------------------------------------------------------------
(define rng (make-pseudo-random-generator))
(parameterize ([current-pseudo-random-generator rng]) (random-seed 20261210))
(define (rand n) (random n rng))
(define (pick xs) (list-ref xs (rand (length xs))))

;; ---- the values ---------------------------------------------------------------------------------
(define core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))
(define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))
(define nodes (if us-core (examples us-core) '()))
(define suite (suite-jobs (collection-file-path "tests/vendor/tests-fhir-r4.xml" "fhirpath")
                          (collection-file-path "tests/inputs-r4" "fhirpath")))

;; kind-of : Item -> Any   what tells items apart for sampling: a node's type, a value's struct
(define (kind-of x)
  (cond [(fhir? x) (fhir-type x)]
        [(struct? x) (vector-ref (struct->vector x) 0)]
        [(string? x) 'string] [(exact-integer? x) 'integer] [(boolean? x) 'boolean] [(symbol? x) 'symbol]
        [else 'other]))

;; items : (listof Item)   at most three of each kind, in the order the material yields them
(define items
  (let ([seen (make-hash)])
    (define (keep x) (and (< (hash-ref seen (kind-of x) 0) 3) (begin (hash-update! seen (kind-of x) add1 0) #t)))
    (define (eval-quietly ast roots)
      (with-handlers ([exn:fail? (lambda (_) '())]) (fp-eval/tree ast roots (make-env roots))))
    (define literal-texts
      '("0" "1" "-1" "2147483647" "-2147483648" "1.5" "0.0" "-2.50" "'abc'" "''" "'  x '" "'a,b'" "true" "false"
        "@2014" "@2014-01" "@2014-01-25" "@2014-01-25T14:30" "@2014-01-25T14:30:00Z" "@2014-01-25T14:30:00.123+02:00"
        "@T12" "@T12:00:00" "4 'mg'" "5 days" "1 year" "2.5 'cm'" "0 'mg'" "7L" "-3L" "'http://loinc.org'" "'1.2.3'"))
    (define from-literals (append-map (lambda (t) (fp-eval/tree (parse-fhirpath t) '() (make-env '()))) literal-texts))
    (define from-material
      (append (for*/list ([j (in-list (if (and core us-core) (search-jobs nodes (list core us-core)) '()))]
                          [x (in-list (eval-quietly (cdr j) (list (car j))))])
                x)
              (for*/list ([j (in-list suite)] [x (in-list (eval-quietly (car j) (cdr j)))]) x)
              nodes))
    (filter keep (append from-literals from-material))))

;; An operand the dialect says is a literal (fhirpath-dialect: a type test's type specifier, fp.fail's
;; kind and message) is drawn from what the lowering makes there, as the verifier holds programs to:
;; the domain the implementations are written for
(define literal-operands
  (hash 'type '((Quantity) (String) (Patient) (FHIR.string) (System.Integer) (Resource) (nonsense) (#f))
        'symbol '((semantic) (execution))           ; fp.fail's kind
        'type-name '((Quantity) (string) (Patient) (FHIR.string) (System.Integer) (Resource) (Nonsense))
        'string '(("unknown function nope()") ("first() arity: got 1 args"))))
;; domain : OpEntry LitKind -> (listof Coll)   a symbol is a type name for a type operator (the
;; parser's: any name), an error kind for fp.fail
(define (domain e k)
  (hash-ref literal-operands (if (and (eq? k 'symbol) (memq (op-entry-id e) '(fp.op.is fp.op.as fp.op.is/fast fp.op.as/fast))) 'type-name k)))
;; literal-at : OpEntry Natural Natural -> LitKind | #f   operand i of n
(define (literal-at e i n)
  (define spec (assq (op-entry-id e) (dialect-literals fhirpath-dialect)))
  (and spec (for/first ([ik (in-list (cdr spec))]
                        #:when (= i (if (negative? (car ik)) (+ n (car ik)) (car ik))))
              (cdr ik))))

;; a-coll : -> Coll   an operand: empty, one item, or two or three
(define (a-coll)
  (case (rand 6)
    [(0) '()]
    [(1 2 3) (list (pick items))]
    [(4) (let ([x (pick items)]) (list x (pick (filter (lambda (y) (equal? (kind-of y) (kind-of x))) items))))]
    [else (for/list ([_ (in-range (+ 2 (rand 2)))]) (pick items))]))
(define (a-singleton) (list (pick items)))
(define (a-several) (let ([c (a-coll)]) (if (and (pair? c) (pair? (cdr c))) c (list (pick items) (pick items)))))

;; ---- calling an entry ----------------------------------------------------------------------------
;; An Operand, for a lazy entry, is (operand Coll|'focus): a procedure (Coll Env -> Coll) that
;; answers its collection, or the focus it is evaluated against.
(define root (if (pair? nodes) (car nodes) #f))
(define focus (if root (list root) '()))
(define (fresh-env) (make-env focus))

;; An Outcome is (list 'value Coll) | (list 'raise exn).
;; call : OpEntry Procedure (listof Coll|'focus) -> Outcome   an eager entry's operands are
;; collections ('focus: the focus); a lazy one's are handed as procedures and its evaluator
(define (call entry impl operands [env (fresh-env)])
  (define (coll-of o coll) (if (eq? o 'focus) coll o))
  (with-handlers ([exn:fail? (lambda (x) (list 'raise x))]
                  [exn:break? raise])
    (parameterize ([current-output-port (open-output-nowhere)] [current-error-port (open-output-nowhere)])
      (list 'value
            (if (op-entry-lazy? entry)
                (impl (for/list ([o (in-list operands)]) (lambda (coll e) (coll-of o coll))) focus env
                      (lambda (operand coll e) (operand coll e)))
                (apply impl env (for/list ([o (in-list operands)]) (coll-of o focus))))))))

;; size : Coll|'focus -> Natural
(define (size o) (if (eq? o 'focus) (length focus) (length o)))
(define (raised? o) (eq? (car o) 'raise))

;; arities : OpEntry -> (listof Natural)   the numbers of operands a call may have (an unbounded
;; maximum read as two more than the minimum)
(define (arities e)
  (define mx (min (op-entry-max e) (+ 2 (op-entry-min e))))
  (range (op-entry-min e) (add1 mx)))

;; operands : OpEntry Natural [#:at (hash i -> Coll)] -> (listof Coll|'focus)   random operands; a
;; lazy entry's arguments are sometimes the focus
(define (operands e n #:at [at (hash)] #:within? [within? #f])
  (for/list ([i (in-range n)])
    (cond [(literal-at e i n) => (lambda (k) (pick (domain e k)))]
          [else (hash-ref at i (lambda ()
                                 (cond [(and (op-entry-lazy? e) (> i 0) (zero? (rand 4))) 'focus]
                                       [(and within? (one-at? e i)) (if (zero? (rand 3)) '() (a-singleton))]
                                       [else (a-coll)])))])))
;; one-at? : OpEntry Natural -> Boolean   is operand i said to hold at most one item?
(define (one-at? e i)
  (match (traits-cardinality (op-entry-traits e))
    [(cardinality cards _) (and (< i (length cards)) (memq (card-count (list-ref cards i)) '(one opt)) #t)]
    [_ #f]))

;; ---- the causes, as predicates -------------------------------------------------------------------
;; cause-holds? : OpEntry Symbol (listof Coll|'focus) -> Boolean   may a raise with these operands be for
;; this cause (ir/catalogue.rkt `causes`)? 'kind, 'terminology, 'name-taken and 'refused hold of any
;; raise (what is of the right kind is not decided here); the others are decided by the operands.
;; 'several holds only when an operand at a position the entry says holds one item ('one or 'opt;
;; every position, when the entry states no cardinality) holds two or more — what fhir/ir/effects
;; relies on to settle the cause (2026-12-10: it held of an operand anywhere before)
(define (cause-holds? e cause ops)
  (case cause
    [(several) (define cards (match (traits-cardinality (op-entry-traits e)) [(cardinality cs _) cs] [_ #f]))
               (for/or ([o (in-list ops)] [i (in-naturals)])
                 (and (>= (size o) 2)
                      (or (not cards) (>= i (length cards)) (memq (card-count (list-ref cards i)) '(one opt)))))]
    [(type) (member (and (pair? ops) (pair? (cdr ops)) (cadr ops)) '((#f) (nonsense) (Nonsense)))]
    [(runaway) (for/or ([o (in-list (cdr ops))]) (> (size o) 0))]
    [(kind terminology name-taken refused) #t]
    [else #f]))
;; cause-named : String -> Symbol | #f
(define (cause-named text) (for/first ([(k v) (in-hash causes)] #:when (equal? v text)) k))

;; ---- the properties ------------------------------------------------------------------------------
;; A Violation is (list OpId Property Operands Outcome Note).
;; bag=? : Coll Coll -> Boolean   the same items as often (told apart by equal?)
(define (bag=? a b)
  (and (= (length a) (length b))
       (let loop ([a a] [b b])
         (cond [(null? a) (null? b)]
               [(member (car a) b) (loop (cdr a) (remove (car a) b))]
               [else #f]))))
(define (same-outcome? a b)
  (if (raised? a) (and (raised? b) (equal? (exn-message (cadr a)) (exn-message (cadr b)))) (equal? a b)))

;; check-entry : OpEntry Procedure Natural -> (listof Violation)   every trait the entry declares,
;; over n samples a property
(define (check-entry e impl n)
  (define id (op-entry-id e))
  (define tr (op-entry-traits e))
  (define (violation prop ops out note) (list id prop ops out note))
  (define (sample-arity) (pick (arities e)))
  (append
   ;; propagates empty
   (match (traits-propagates tr)
     [(propagation 'empty positions)
      (for*/list ([i (in-list positions)] [_ (in-range n)]
                  [k (in-value (max (add1 i) (sample-arity)))] #:when (<= k (op-entry-max e))
                  #:unless (literal-at e i k)
                  [ops (in-value (operands e k #:at (hash i '()) #:within? #t))]
                  [out (in-value (call e impl ops))]
                  #:unless (equal? out '(value ())))
        (violation 'propagates-empty ops out (format "operand ~a empty" i)))]
     [_ '()])
   ;; cardinality: one-or-raise operands, and an 'opt result
   (match (traits-cardinality tr)
     [(cardinality cards result)
      (append
       (for*/list ([(c j) (in-indexed cards)] #:when (equal? c (card 'one 'raise))
                   [_ (in-range n)]
                   [k (in-value (max (add1 j) (sample-arity)))] #:when (<= k (op-entry-max e))
                   #:unless (literal-at e j k)
                   [ops (in-value (for/list ([i (in-range k)]) (cond [(= i j) (a-several)]
                                                                      [(literal-at e i k) => (lambda (kd) (pick (domain e kd)))]
                                                                      [else (a-singleton)])))]
                   [out (in-value (call e impl ops))]
                   #:unless (raised? out))
         (violation 'cardinality ops out (format "operand ~a holds several items and did not raise" j)))
       (if (memq (card-count result) '(one opt))
           (for*/list ([_ (in-range n)] [ops (in-value (operands e (sample-arity)))] [out (in-value (call e impl ops))]
                       #:when (and (not (raised? out)) (> (length (cadr out)) 1)))
             (violation 'cardinality ops out "the result holds several items"))
           '()))]
     [_ '()])
   ;; raises
   (let ([causes (traits-raises tr)])     ; texts
     (append
      (for/list ([c (in-list causes)] #:unless (cause-named c))
        (violation 'raises '() #f (format "no predicate for the cause ~s" c)))
      (for*/list ([_ (in-range (* 2 n))] [ops (in-value (operands e (sample-arity)))] [out (in-value (call e impl ops))]
                  #:when (raised? out)
                  #:unless (and (exn:fp? (cadr out)) (for/or ([c (in-list causes)]) (cause-holds? e (cause-named c) ops))))
        (violation 'raises ops out (if (exn:fp? (cadr out)) "a raise for no cause it names" "the host raised, not FHIRPath")))))
   ;; order
   (if (traits-order-sensitive? tr)
       '()
       (for*/list ([_ (in-range n)] [k (in-value (sample-arity))] [j (in-range k)] #:unless (literal-at e j k)
                   [ops (in-value (operands e k #:at (hash j (a-several))))]
                   [perm (in-value (list-set ops j (let ([o (list-ref ops j)]) (append (cdr o) (list (car o))))))]
                   [a (in-value (call e impl ops))] [b (in-value (call e impl perm))]
                   #:unless (or (and (raised? a) (raised? b))
                                (and (not (raised? a)) (not (raised? b)) (bag=? (cadr a) (cadr b)))))
         (violation 'order (list ops perm) (list a b) (format "operand ~a permuted" j))))
   ;; purity: the same answer twice
   (if (for/and ([f (in-list (op-entry-effects e))]) (memq f '(pure may-raise)))
       (for*/list ([_ (in-range n)] [ops (in-value (operands e (sample-arity)))]
                   [env (in-value (fresh-env))]
                   [a (in-value (call e impl ops env))] [b (in-value (call e impl ops env))]
                   #:unless (same-outcome? a b))
         (violation 'pure ops (list a b) "two calls answered differently"))
       '())
   ;; monoid
   (match (traits-monoid tr)
     [(monoid combine unit absorbing commutative?) (check-monoid e impl n combine unit absorbing commutative? violation)]
     [_ '()])))

;; in-indexed : (listof X) -> (sequence X Natural)
(define (in-indexed xs) (in-parallel (in-list xs) (in-naturals)))

;; check-monoid : … -> (listof Violation)
;; combine(a, b): a binary operation is called with a and b; a unary one (fp.min) with a ++ b
(define (check-monoid e impl n combine unit absorbing commutative? violation)
  (define ce (op-entry-named combine))
  (define ci (implementation-of combine))
  (define (comb a b)
    (if (= (op-entry-min ce) 2) (call ce ci (list a b)) (call ce ci (list (append a b)))))
  (define (f s) (call e impl (list s)))
  ;; the fold's own values: f over parts made of the items it takes one at a time without raising
  (define domain-items (for/list ([x (in-list items)] #:unless (raised? (f (list x)))) x))
  (define parts (if (null? domain-items)
                    '()
                    (for*/list ([_ (in-range (* 4 n))]
                                [s (in-value (for/list ([_ (in-range (rand 4))]) (pick domain-items)))]
                                #:unless (raised? (f s)))
                      s)))
  (define values* (remove-duplicates (for/list ([s (in-list parts)]) (cadr (f s)))))
  (define (unit-coll v) (if (boolean? v) (list v) (list v)))
  (append
   (if unit
       (for*/list ([a (in-list values*)] [out (in-value (comb (unit-coll unit) a))] #:unless (equal? out (list 'value a)))
         (violation 'monoid a out "unit ∘ a is not a"))
       '())
   (if absorbing
       (for*/list ([a (in-list values*)] [out (in-value (comb (unit-coll absorbing) a))]
                   #:unless (equal? out (list 'value (unit-coll absorbing))))
         (violation 'monoid a out "absorbing ∘ a is not absorbing"))
       '())
   (for*/list ([_ (in-range n)] #:when (pair? values*)
               [a (in-value (pick values*))] [b (in-value (pick values*))] [c (in-value (pick values*))]
               [ab (in-value (comb a b))] [bc (in-value (comb b c))]
               #:unless (or (raised? ab) (raised? bc))
               [l (in-value (comb (cadr ab) c))] [r (in-value (comb a (cadr bc)))]
               #:unless (same-outcome? l r))
     (violation 'monoid (list a b c) (list l r) "not associative"))
   (if commutative?
       (for*/list ([_ (in-range n)] #:when (pair? values*)
                   [a (in-value (pick values*))] [b (in-value (pick values*))]
                   [ab (in-value (comb a b))] [ba (in-value (comb b a))]
                   #:unless (same-outcome? ab ba))
         (violation 'monoid (list a b) (list ab ba) "not commutative"))
       '())
   ;; the fold split anywhere: f(s1 ++ s2) = combine(f(s1), f(s2)), the parts non-empty without a unit
   (for*/list ([_ (in-range n)] #:when (pair? parts)
               [s1 (in-value (pick parts))] [s2 (in-value (pick parts))]
               #:when (or unit (and (pair? s1) (pair? s2)))
               [whole (in-value (f (append s1 s2)))] #:unless (raised? whole)
               [split (in-value (comb (cadr (f s1)) (cadr (f s2))))]
               #:unless (same-outcome? whole split))
     (violation 'monoid (list s1 s2) (list whole split) "the fold split in two is not the whole"))))

;; ---- the run ---------------------------------------------------------------------------------------
;; samples : a property's samples; TRAITS_SAMPLES for a longer run (the run reported in CLAUDE.md)
(define samples (let ([v (getenv "TRAITS_SAMPLES")]) (or (and v (string->number v)) 60)))
(define fhirpath-entries (filter (lambda (e) (eq? (op-entry-owner e) 'fhirpath)) (op-entries)))

(define (set-add* xs x) (if (memq x xs) xs (cons x xs)))
(define (brief x)
  (cond [(eq? x 'focus) "focus"]
        [(and (pair? x) (memq (car x) '(value raise)))
         (if (eq? (car x) 'raise) (format "raise ~s" (let ([m (if (exn? (cadr x)) (exn-message (cadr x)) (cadr x))]) (substring m 0 (min 90 (string-length m)))))
             (format "value ~a" (brief (cadr x))))]
        [(list? x) (format "[~a]" (string-join (map brief x) " "))]
        [(fhir? x) (format "~a" (fhir-type x))]
        [(struct? x) (let ([s (format "~.a" x)]) (substring s 0 (min 50 (string-length s))))]
        [else (format "~s" x)]))
(define (show v)
  (match v
    [(list id prop ops out note)
     (format "    ~a ~a: ~a\n      operands ~a\n      ~a\n" id prop note (brief ops) (brief out))]))
(module+ test
(cond
  [(null? items) (printf "traits-test: skipped (no material)\n")]
  [else
   (define verbose? (getenv "TRAITS_VERBOSE"))
   (define only (let ([v (getenv "TRAITS_ONLY")]) (and v (map string->symbol (string-split v ",")))))
   (define violations
     (append-map (lambda (e)
                   (define t0 (current-inexact-milliseconds))
                   (define vs (check-entry e (implementation-of (op-entry-id e)) samples))
                   (when verbose? (eprintf "~a ~a ms ~a\n" (op-entry-id e) (round (- (current-inexact-milliseconds) t0)) (length vs)))
                   vs)
                 (if only (filter (lambda (e) (memq (op-entry-id e) only)) fhirpath-entries) fhirpath-entries)))
   (define by-prop (for/fold ([h (hash)]) ([v (in-list violations)]) (hash-update h (cadr v) (lambda (ids) (set-add* ids (car v))) '())))
   (printf "  traits: ~a entries, ~a items of ~a kinds, ~a samples a property; ~a violations\n"
           (length fhirpath-entries) (length items) (length (remove-duplicates (map kind-of items))) samples (length violations))
   (for ([(p ids) (in-hash by-prop)]) (printf "    ~a: ~a\n" p (sort ids symbol<?)))
   (define counts (for/fold ([h (hash)]) ([v (in-list violations)]) (hash-update h (list (car v) (cadr v) (list-ref v 4)) add1 0)))
   (for ([v (in-list (remove-duplicates violations (lambda (a b) (and (eq? (car a) (car b)) (eq? (cadr a) (cadr b)) (equal? (list-ref a 4) (list-ref b 4))))))])
     (printf "    (~a times)\n" (hash-ref counts (list (car v) (cadr v) (list-ref v 4))))
     (display (show v)))
   (check-equal? (length violations) 0 "a trait the catalogue declares does not hold")
   ;; a variant (ir/variants.rkt) answers what its base answers: the same value or the same error,
   ;; over operands drawn as for its traits (twice each, so a remembered answer is asked too)
   (define variant-differences
     (for*/list ([e (in-list fhirpath-entries)]
                 [v (in-value (variant-of (op-entry-id e)))] #:when v
                 [_ (in-range (* 10 samples))]
                 [ops (in-value (operands e (pick (arities e))))]
                 [out (in-value (call e (implementation-of (op-entry-id e)) ops))]
                 #:unless (and (same-outcome? out (call e (implementation-of v) ops))
                               (same-outcome? out (call e (implementation-of v) ops))))
       (list v ops)))
   (printf "  variants: ~a differ from their bases\n" (length variant-differences))
   (check-equal? variant-differences '() "a variant answers otherwise than its base")
   ;; planted wrong traits are found: each property can fail
   (define (planted id f)
     (define e (op-entry-named id))
     (define tr (f (op-entry-traits e)))
     (define wrong (make-op-entry id #:min (op-entry-min e) #:max (op-entry-max e) #:lazy? (op-entry-lazy? e)
                                  #:effects (if (null? (traits-raises tr)) (remq 'may-raise (op-entry-effects e)) (op-entry-effects e))
                                  #:owner 'tests #:traits tr))
     (map cadr (check-entry wrong (implementation-of id) samples)))
   (check-not-false (memq 'propagates-empty (planted 'fp.count (lambda (t) (struct-copy traits t [propagates (propagation 'empty '(0))])))))
   (check-not-false (memq 'cardinality (planted 'fp.select (lambda (t) (struct-copy traits t [cardinality (cardinality (list (card 'many 'none) (card 'many 'none)) (card 'opt 'none))])))))
   (check-not-false (memq 'cardinality (planted 'fp.combine (lambda (t) (struct-copy traits t [cardinality (cardinality (list (card 'many 'none) (card 'one 'raise)) (card 'many 'none))])))))
   (check-not-false (memq 'raises (planted 'fp.single (lambda (t) (struct-copy traits t [raises '()])))))
   (check-not-false (memq 'raises (planted 'fp.upper (lambda (t) (struct-copy traits t [raises (list (hash-ref causes 'several))])))))
   ;; the several-items cause holds only at a position said to hold one item: `and` (whose only cause
   ;; it is) said to take any number at both cannot explain its raise for several (what
   ;; fhir/ir/effects settles by)
   (check-not-false (memq 'raises (planted 'fp.op.and (lambda (t) (struct-copy traits t [cardinality (cardinality (list (card 'many 'none) (card 'many 'none)) (card 'opt 'none))])))))
   ;; a result said to hold at most one item that holds more
   (check-not-false (memq 'cardinality (planted 'fp.children (lambda (t) (struct-copy traits t [cardinality (cardinality (list (card 'many 'none)) (card 'opt 'none))])))))
   (check-not-false (memq 'order (planted 'fp.first (lambda (t) (struct-copy traits t [order-sensitive? #f])))))
   (check-not-false (memq 'monoid (planted 'fp.sum (lambda (t) (struct-copy traits t [monoid (monoid 'fp.op.- #f #f #t)])))))
   (check-not-false (memq 'monoid (planted 'fp.min (lambda (t) (struct-copy traits t [monoid (monoid 'fp.min #f #f #t)])))))
   (check-not-false (memq 'monoid (planted 'fp.allTrue (lambda (t) (struct-copy traits t [monoid (monoid 'fp.op.and #f #t #t)])))))
   (let* ([e (op-entry-named 'fp.defineVariable)] [wrong (struct-copy op-entry e [effects '(pure may-raise)])])
     (check-not-false (memq 'pure (map cadr (check-entry wrong (implementation-of 'fp.defineVariable) samples)))))]))
