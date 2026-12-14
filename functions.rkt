#lang racket/base

;;; functions.rkt — the FHIRPath function library.
;;;
;;; A Coll is a (listof Item): the collection model of value.rkt (an Item is a typed node, a
;;; System value, or a terminology handle). Every function takes a Coll and answers a Coll.
;;;
;;; A Fn is (fn proc lazy? min max) — one entry of the catalogue, which is DATA (`TABLE`,
;;; name -> Fn, filled by `def!`):
;;;   proc  : Coll (listof Arg) Env Evaluator -> Coll
;;;   lazy? : when #f the Args are the already-evaluated argument Colls; when #t they are the raw
;;;           argument ASTs, and proc calls `ev` itself (where/select/repeat/all/iif/aggregate/
;;;           trace/defineVariable/sort and the type functions is/as/ofType — the ones that bind
;;;           $this/$index per item or read a type specifier)
;;;   min/max : the arity the call must satisfy
;;; An Evaluator is (ast Coll Env -> Coll): eval.rkt's fp-eval, passed in so this module does not
;;; depend on it.
;;;
;;; Conventions below: `s` is the subject Coll, `a` the Args, `e` the Env, `ev` the Evaluator.
;;; A function on a missing or empty input answers '(); a singleton is demanded with `sing`.

(require racket/contract racket/list racket/string racket/math racket/date
         ;; FHIR's own codes and extensions, generated from the core packages (fhir/codegen/guide.rkt)
         (only-in fhir/core/r5/codes code:concept-subsumption-outcome)
         (only-in fhir/core/r4/extensions ext:valueset-unclosed)
         (only-in fhir/kernel/extension-definition extension-definition-url)
         (submod "error.rkt" unchecked)
         (only-in fhir/model/node fhir? fhir-type fhir-ref fhir-fields)
         (only-in fhir/model/base primitive-type? element-extension element-id)
         (only-in (submod "value.rkt" unchecked) item->system item-fhir-type item-system-type value-less? fp-quantity fp-quantity?
                  fp-quantity-value fp-quantity-unit fp-quantity-calendar? fp-long fp-long? fp-long-v as-decimal)
         (only-in (submod "types.rkt" unchecked) item-is? item-of-type? known-type? type-info-of item-of-type-tester)
         (only-in (submod "value.rkt" unchecked) typeinfo)
         (only-in (submod "navigate.rkt" unchecked) node-children navigate element-name-of)
         (only-in (submod "equality.rkt" unchecked) member=? distinct=)
         (only-in (submod "decimal.rkt" unchecked) fp-decimal? parse-decimal integer->decimal decimal->exact
                  decimal->string decimal-round decimal-precision fp-decimal decimal-cmp)
         (only-in (submod "temporal-ops.rkt" unchecked) value->moment moment? moment-kind moment->string parse-fp-date calendar-problem
                  parse-fp-datetime parse-fp-time moment moment-year moment-month moment-day
                  moment-compare moment-prec moment-frac moment-boundary moment-hour moment-minute
                  moment-second moment-tzmin ymd->jdn frac->ms)
         (only-in (submod "quantity.rkt" unchecked) make-quantity quantity->string calendar-unit? quantity-compare)
         (only-in (submod "environment.rkt" unchecked) env-with-item env-with-this env-with-total env-define-var
                  env-clone-vars env-var-bound? env-this env-root env-lookup-external)
         (only-in "terminology.rkt" tx-service? tx-service-expand tx-service-validate tx-service-translate
                  tx-service-subsumes)
         (only-in (submod "regex.rkt" unchecked) regex-matches? regex-replace)
         (only-in (submod "operators.rkt" unchecked) apply-binop)
         (only-in "parser/ast.rkt" fp-invoke? fp-invoke-name fp-invoke-target
                  fp-unop? fp-unop-op fp-unop-operand fp-desc? fp-desc-key)
         (only-in fhir/serialize/to-json node->jsexpr)
         (only-in fhir/operation parameters->inputs)
         (only-in "weight.rkt" extension-weight form-weights code-system-weight)
         (only-in net/base64 base64-encode base64-decode))

(provide (contract-out #:unprotected-submodule unchecked
          [function-known? (-> symbol? boolean?)]
          ;; #f, or a box of the references resolve() looked for and did not find (newest first)
          [current-unresolved-references (parameter/c (or/c #f box?))]
          [apply-function  (-> symbol? list? (listof any/c) any/c procedure? list? list?)]
          ;; apply-function with the function found and its arity checked once (the compiled evaluator)
          [function-applier (-> symbol? (listof any/c) procedure? procedure?)]))
;; In-package callers require (submod "functions.rkt" unchecked): the same names without their
;; contracts (the contracts are for callers outside the package).
;; The IR (ir/*.rkt) reads the catalogue and the pieces its back ends share with the evaluators:
(module+ unchecked
  (provide (struct-out fn) function-entry function-names call-problem
           as-sys str1 proj-env repeat-proj repeat-all sys-cmp keys-cmp/dirs
           of-type-core of-type-core/fast is-core as-core))

;; ---- dispatch -------------------------------------------------------------------------------
(struct fn (proc lazy? min max) #:transparent)

;; function-known? : Symbol -> Boolean   is there a function of this name?
(define (function-known? name) (and (hash-ref TABLE name #f) #t))
;; function-entry : Symbol -> Fn | #f
(define (function-entry name) (hash-ref TABLE name #f))
;; function-names : -> (listof Symbol)   every function of the catalogue, sorted
(define (function-names) (sort (hash-keys TABLE) symbol<?))

;; call-problem : Symbol Nat -> String | #f   the semantic error a call of this name with n
;; arguments raises (apply-function's words, without "fhirpath: "), or #f when it is a call
(define (call-problem name n)
  (define f (hash-ref TABLE name #f))
  (cond [(not f) (cond [(hash-ref not-implemented name #f)
                        => (lambda (why) (format "~a() is not implemented here: ~a" name why))]
                       [else (format "unknown function ~a()" name)])]
        [(or (< n (fn-min f)) (> n (fn-max f))) (format "~a() arity: got ~a args" name n)]
        [else #f]))

;; apply-function : Symbol Coll (listof ast) Env Evaluator Coll -> Coll
;; call the named function on `subject`: check the arity, then hand a lazy function the ASTs and an
;; eager one their values. `focus` is the collection the call appears in (the outer focus); eager
;; arguments are evaluated against it, not against the function's subject — so e.g.
;; combine(name.family) resolves name.family from the invocation context, and inside select() from
;; the per-item projection context.
(define (apply-function name subject arg-asts env ev focus)
  (define f (hash-ref TABLE name #f))
  (unless f
    (fp-error 'semantic (cond [(hash-ref not-implemented name #f)
                               => (lambda (why) (format "~a() is not implemented here: ~a" name why))]
                              [else (format "unknown function ~a()" name)])))
  (define n (length arg-asts))
  (when (or (< n (fn-min f)) (> n (fn-max f)))
    (fp-error 'semantic (format "~a() arity: got ~a args" name n)))
  (if (fn-lazy? f)
      ((fn-proc f) subject arg-asts env ev)
      ;; each argument evaluates in its own scope frame (sibling args are independent)
      ((fn-proc f) subject (map (lambda (a) (ev a focus (env-clone-vars env))) arg-asts) env ev)))

;; function-applier : Symbol (listof ast) Evaluator -> (Coll Env Coll -> Coll)   apply-function for
;; one call, decided once: the function looked up and its arity checked when the call is compiled,
;; not each time it runs. The procedure takes the subject, the environment and the focus. A call
;; that apply-function would refuse (no such function, a wrong number of arguments) still raises
;; when it runs, and only then.
(define (function-applier name arg-asts ev)
  (define f (hash-ref TABLE name #f))
  (define n (length arg-asts))
  (cond
    [(or (not f) (< n (fn-min f)) (> n (fn-max f)))
     (lambda (subject env focus) (apply-function name subject arg-asts env ev focus))]
    [(fn-lazy? f)
     (define proc (fn-proc f))
     (lambda (subject env focus) (proc subject arg-asts env ev))]
    [(null? arg-asts)
     (define proc (fn-proc f))
     (lambda (subject env focus) (proc subject '() env ev))]
    [else
     (define proc (fn-proc f))
     (lambda (subject env focus)
       (proc subject (map (lambda (a) (ev a focus (env-clone-vars env))) arg-asts) env ev))]))

;; not-implemented : (hash Symbol -> String)   functions FHIR or the current build defines that this
;; engine does not, and what each would need; using one says so (it was "unknown function")
(define not-implemented
  (hasheq 'htmlChecks "FHIR's htmlChecks() checks narrative XHTML, which this engine does not read"
          'elementDefinition "FHIR's elementDefinition() needs the StructureDefinition an element was validated against"
          'slice "FHIR's slice() needs the profile the resource was validated against"
          'checkModifiers "FHIR's checkModifiers() needs the profiles in context"
          ))

;; ---- reading the subject and the arguments --------------------------------------------------
;; sing : Coll -> Item | 'empty   the one item, or an execution error on several
(define (sing coll) (cond [(null? coll) 'empty] [(null? (cdr coll)) (car coll)]
                          [else (fp-error 'execution "expected a singleton")]))
;; bool-coll : Boolean -> Coll
(define (bool-coll b) (list b))
;; as-sys : Coll -> SystemValue | 'empty   the singleton's System value
(define (as-sys coll) (let ([x (sing coll)]) (if (eq? x 'empty) 'empty (item->system x))))
;; truthy : Coll -> Boolean | 'empty   a singleton Boolean (strict: anything else is an error)
(define (truthy coll)
  (define x (as-sys coll))
  (cond [(eq? x 'empty) 'empty] [(boolean? x) x] [else (fp-error 'execution "expected Boolean")]))
;; str1 : Coll -> String | #f   a singleton String, #f when empty, an error on another type
(define (str1 coll) (let ([x (as-sys coll)])
                      (cond [(eq? x 'empty) #f] [(string? x) x]
                            [else (fp-error 'execution "expected a String")])))
;; int1 : Coll -> Integer | #f   a singleton Integer (or Long), #f otherwise
(define (int1 coll) (let ([x (as-sys coll)]) (cond [(exact-integer? x) x] [(fp-long? x) (fp-long-v x)] [else #f])))
;; string-of : Item | #f -> String | #f   the item's System value when it is a String
(define (string-of item) (and item (let ([v (item->system item)]) (and (string? v) v))))
;; require-booleans : Coll -> Void   an execution error unless every item is a Boolean
(define (require-booleans s)
  (for ([x (in-list s)])
    (unless (boolean? (item->system x)) (fp-error 'execution "expected a collection of Booleans"))))

;; ---- resolve() ------------------------------------------------------------------------------
;; resolve-one : Item Env -> Coll
;; a Reference node or a reference string -> the resource(s) it points to: `#id` in the root's
;; contained resources, anything else among the entries of a root Bundle
(define (resolve-one item e)
  (define ref (ref-of item))
  (define found
    (cond [(not ref) '()]
          [(string-prefix? ref "#") (find-contained (substring ref 1) e)]
          [else (find-in-bundle ref e)]))
  (define log (current-unresolved-references))
  (when (and log ref (null? found)) (set-box! log (cons ref (unbox log))))
  found)
;; current-unresolved-references : (parameter (or #f (box (listof String))))
;; resolve() answers nothing for a reference that is not in the input (another resource on a
;; server, say), which an expression cannot tell from a reference to nothing. A caller that must
;; know — a validator deciding whether `provider.all(resolve() is Practitioner)` is broken or
;; cannot be decided — sets a box here, and each reference looked for and not found is put in it.
(define current-unresolved-references (make-parameter #f))
;; ref-of : Item -> String | #f   a Reference's `reference`, or the item itself when it is a string
(define (ref-of item)
  (if (fhir? item)
      (let ([r (navigate (list item) 'reference)]) (and (pair? r) (string-of (car r))))
      (string-of item)))
;; root-resource : Env -> Node | #f   the root collection's single resource
(define (root-resource e)
  (define root (env-root e))
  (and (pair? root) (fhir? (car root)) (car root)))
;; ref-list : Node Symbol -> (listof Item)   a field as a list, whether absent, one or many
(define (ref-list n key)
  (define x (fhir-ref n key #f))
  (cond [(list? x) x] [x (list x)] [else '()]))
;; find-in-bundle : String Env -> Coll
;; the entries of the root Bundle matching the reference: by fullUrl, by the entry resource's
;; Type/id (a relative reference), or by an absolute reference ending in that Type/id
(define (find-in-bundle ref e)
  (define root (root-resource e))
  (if (and root (eq? (fhir-type root) 'Bundle))
      (for/list ([en (in-list (ref-list root 'entry))]
                 #:when (entry-matches? en ref))
        (fhir-ref en 'resource #f))
      '()))
;; entry-matches? : Node String -> Boolean
(define (entry-matches? en ref)
  (define full (string-of (fhir-ref en 'fullUrl #f)))
  (define res (fhir-ref en 'resource #f))
  (define tid (and (fhir? res) (contained-id res) (format "~a/~a" (fhir-type res) (contained-id res))))
  (or (and full (equal? full ref))
      (and tid (or (equal? tid ref) (string-suffix? ref (string-append "/" tid))))
      #f))
;; find-contained : String Env -> Coll   the root resource's contained resources with this id
(define (find-contained id e)
  (define root (root-resource e))
  (if root
      (filter (lambda (r) (equal? (contained-id r) id)) (ref-list root 'contained))
      '()))
;; contained-id : Item -> String | #f   a resource's id
(define (contained-id r) (and (fhir? r) (string-of (fhir-ref r 'id #f))))

;; ---- type specifiers and rendering ----------------------------------------------------------
;; checked-type : Symbol|#f -> Symbol   a type specifier read from an argument (#f: it was none),
;; validated to be a real type (else a semantic error)
(define (checked-type t)
  (unless t (fp-error 'semantic "expected a type specifier"))
  (unless (known-type? t) (fp-error 'semantic (format "unknown type ~a" t)))
  t)

;; ast->type/maybe : ast -> Symbol | #f   ast->type, #f where it raises
(define (ast->type/maybe a) (with-handlers ([exn:fp? (lambda (_) #f)]) (ast->type a)))

;; ast->type : ast -> Symbol   a type-specifier AST (Quantity, System.Decimal, …)
(define (ast->type a)
  (let loop ([a a])
    (cond
      [(and (fp-invoke? a) (not (fp-invoke-target a))) (fp-invoke-name a)]
      [(fp-invoke? a) (string->symbol (string-append (symbol->string (loop (fp-invoke-target a)))
                                                      "." (symbol->string (fp-invoke-name a))))]
      [else (fp-error 'semantic "expected a type specifier")])))

;; item->string : Item -> String   render an item (toString / join / string coercion)
(define (item->string x)
  (define s (item->system x))
  (cond
    [(string? s) s]
    [(boolean? s) (if s "true" "false")]
    [(exact-integer? s) (number->string s)]
    [(fp-long? s) (number->string (fp-long-v s))]
    [(fp-decimal? s) (decimal->string s)]
    [(moment? s) (let ([str (moment->string s)]) (substring str 1))] ; drop leading @
    [(value->moment s) => (lambda (m) (substring (moment->string m) 1))]
    [(fp-quantity? s) (quantity->string s)]
    [(fhir? x) (fp-error 'execution "cannot convert complex value to String")]
    [else (format "~a" s)]))

;; ---- the catalogue --------------------------------------------------------------------------
;; TABLE : (hash Symbol -> Fn)
(define TABLE (make-hasheq))
;; def! : Symbol Proc [#:lazy? Boolean] [#:min Nat] [#:max Nat] -> Void   register one function
(define (def! name proc #:lazy? [lazy? #f] #:min [mn 0] #:max [mx 0])
  (hash-set! TABLE name (fn proc lazy? mn mx)))

;; existence / subsetting -----------------------------------------------------------------------
(def! 'empty     (lambda (s a e ev) (bool-coll (null? s))))
(def! 'exists    #:lazy? #t #:max 1
      (lambda (s a e ev) (bool-coll (pair? (if (null? a) s (filter-where s (car a) e ev))))))
(def! 'count     (lambda (s a e ev) (list (length s))))
(def! 'first     (lambda (s a e ev) (if (null? s) '() (list (car s)))))
(def! 'last      (lambda (s a e ev) (if (null? s) '() (list (last s)))))
(def! 'tail      (lambda (s a e ev) (if (null? s) '() (cdr s))))
(def! 'single    (lambda (s a e ev) (cond [(null? s) '()] [(null? (cdr s)) s]
                                          [else (fp-error 'execution "single() on multiple")])))
(def! 'skip      #:min 1 #:max 1 (lambda (s a e ev) (let ([n (int1 (car a))])
                                                       (cond [(not n) s]                ; a non-integer count: unchanged
                                                             [(< n (length s)) (drop s (max 0 n))]
                                                             [else '()]))))
(def! 'take      #:min 1 #:max 1 (lambda (s a e ev) (let ([n (int1 (car a))]) (if n (take s (max 0 (min n (length s)))) '()))))
(def! 'distinct  (lambda (s a e ev) (dedup= s)))
(def! 'isDistinct (lambda (s a e ev) (bool-coll (= (length s) (length (dedup= s))))))
(def! 'intersect #:min 1 #:max 1 (lambda (s a e ev) (dedup= (filter (lambda (x) (member-of? x (car a))) s))))
(def! 'exclude   #:min 1 #:max 1 (lambda (s a e ev) (filter (lambda (x) (not (member-of? x (car a)))) s)))
;; combine(other [, preserveOrder]): the order is always kept (the current build's second argument)
(def! 'combine   #:min 1 #:max 2 (lambda (s a e ev) (append s (car a))))
(def! 'union     #:min 1 #:max 1 (lambda (s a e ev) (dedup= (append s (car a)))))
(def! 'subsetOf  #:min 1 #:max 1 (lambda (s a e ev) (bool-coll (for/and ([x s]) (member-of? x (car a))))))
(def! 'supersetOf #:min 1 #:max 1 (lambda (s a e ev) (bool-coll (for/and ([x (car a)]) (member-of? x s)))))
(def! 'allTrue   (lambda (s a e ev) (require-booleans s) (bool-coll (for/and ([x s]) (eq? (item->system x) #t)))))
(def! 'anyTrue   (lambda (s a e ev) (require-booleans s) (bool-coll (for/or  ([x s]) (eq? (item->system x) #t)))))
(def! 'allFalse  (lambda (s a e ev) (require-booleans s) (bool-coll (for/and ([x s]) (eq? (item->system x) #f)))))
(def! 'anyFalse  (lambda (s a e ev) (require-booleans s) (bool-coll (for/or  ([x s]) (eq? (item->system x) #f)))))

;; filtering / projection (lazy) ---------------------------------------------------------------
(def! 'where  #:lazy? #t #:min 1 #:max 1 (lambda (s a e ev) (filter-where s (car a) e ev)))
(def! 'all    #:lazy? #t #:min 1 #:max 1
      (lambda (s a e ev) (bool-coll (for/and ([x s] [i (in-naturals)])
                                      (eq? #t (as-sys (ev (car a) (list x) (proj-env e x i))))))))
(def! 'select #:lazy? #t #:min 1 #:max 1
      (lambda (s a e ev) (append-map (lambda (x i) (ev (car a) (list x) (proj-env e x i))) s (range (length s)))))
(def! 'repeat #:lazy? #t #:min 1 #:max 1 (lambda (s a e ev) (repeat-proj s (car a) e ev)))
;; beyond N1 (the current build, STU): repeatAll keeps duplicates; coalesce is the first non-empty
;; argument, the later ones not evaluated
(def! 'repeatAll #:lazy? #t #:min 1 #:max 1 (lambda (s a e ev) (repeat-all s (car a) e ev)))
(def! 'coalesce #:lazy? #t #:min 1 #:max 100
      (lambda (s a e ev)
        (define e* (env-with-this e s))
        (or (for/or ([arg (in-list a)]) (let ([v (ev arg s e*)]) (and (pair? v) v))) '())))

;; boolean / iif -------------------------------------------------------------------------------
(def! 'not (lambda (s a e ev)
             (cond [(null? s) '()]
                   [(and (null? (cdr s)) (boolean? (item->system (car s)))) (list (not (item->system (car s))))]
                   [(null? (cdr s)) (list #f)]              ; a non-boolean singleton is truthy
                   [else (fp-error 'execution "not() on multiple items")])))
(def! 'iif #:lazy? #t #:min 2 #:max 3
      (lambda (s a e ev)
        (when (> (length s) 1) (fp-error 'execution "iif() requires a singleton input"))
        (define e* (env-with-this e s))                 ; criterion/branches see $this = input
        (define c (truthy (ev (car a) s e*)))
        (cond [(eq? c #t) (ev (cadr a) s e*)]
              [(>= (length a) 3) (ev (caddr a) s e*)]    ; false OR empty -> else branch
              [else '()])))

;; conversions ---------------------------------------------------------------------------------
;; toString() of a value that has no string form (a complex value: a CodeableConcept, a Reference)
;; is empty, as toInteger() of one is — the specification lists what converts and makes the rest
;; no answer, never an error (it raised "cannot convert complex value to String")
(define (complex-value? x) (fhir? (item->system x)))
(def! 'toString (lambda (s a e ev) (cond [(null? s) '()]
                                         [(complex-value? (sing s)) '()]
                                         [else (list (item->string (sing s)))])))
(def! 'toInteger (lambda (s a e ev) (conv s ->integer)))
(def! 'toDecimal (lambda (s a e ev) (conv s ->decimal)))
(def! 'toBoolean (lambda (s a e ev) (conv s ->boolean)))
(def! 'toQuantity #:max 1 (lambda (s a e ev) (conv s ->quantity)))
(def! 'convertsToInteger (lambda (s a e ev) (converts s ->integer)))
;; beyond N1: Long (64-bit)
(def! 'toLong (lambda (s a e ev) (conv s ->long)))
(def! 'convertsToLong (lambda (s a e ev) (converts s ->long)))
(def! 'convertsToDecimal (lambda (s a e ev) (converts s ->decimal)))
(def! 'convertsToBoolean (lambda (s a e ev) (converts s ->boolean)))
(def! 'convertsToString  (lambda (s a e ev) (converts s (lambda (x) (if (complex-value? x) 'no (item->string x))))))
(def! 'convertsToQuantity #:max 1 (lambda (s a e ev) (converts s ->quantity)))
(def! 'toDate     (lambda (s a e ev) (conv s ->date)))
(def! 'toDateTime (lambda (s a e ev) (conv s ->datetime)))
(def! 'toTime     (lambda (s a e ev) (conv s ->time)))
(def! 'convertsToDate     (lambda (s a e ev) (converts s ->date)))
(def! 'convertsToDateTime (lambda (s a e ev) (converts s ->datetime)))
(def! 'convertsToTime     (lambda (s a e ev) (converts s ->time)))

;; current date/time
(def! 'today     (lambda (s a e ev) (list (today-moment))))
(def! 'now       (lambda (s a e ev) (list (now-moment))))
(def! 'timeOfDay (lambda (s a e ev) (list (timeofday-moment))))

;; strings -------------------------------------------------------------------------------------
(def! 'length (lambda (s a e ev) (str-op s string-length)))
(def! 'upper  (lambda (s a e ev) (str-op s string-upcase)))
(def! 'lower  (lambda (s a e ev) (str-op s string-downcase)))
(def! 'trim   (lambda (s a e ev) (str-op s string-trim)))
(def! 'toChars    (lambda (s a e ev) (let ([x (str1 s)]) (if x (map string (string->list x)) '()))))
(def! 'startsWith #:min 1 #:max 1 (lambda (s a e ev) (str2 s a string-prefix?)))
(def! 'endsWith   #:min 1 #:max 1 (lambda (s a e ev) (str2 s a string-suffix?)))
(def! 'contains   #:min 1 #:max 1 (lambda (s a e ev) (str2 s a string-contains?)))
(def! 'indexOf    #:min 1 #:max 1 (lambda (s a e ev) (str2 s a index-of-substring)))
;; beyond N1: lastIndexOf ('' is at the end: the string's length)
(def! 'lastIndexOf #:min 1 #:max 1 (lambda (s a e ev) (str2 s a last-index-of-substring)))
;; matches / matchesFull / replaceMatches read PCRE (regex.rkt); the optional flags (`i`, `m`) are
;; the current build's, beyond N1
(def! 'matches    #:min 1 #:max 2 (lambda (s a e ev) (str2 s a (lambda (x p) (regex-matches? x p (flags-arg a 1))))))
(def! 'matchesFull #:min 1 #:max 2
      (lambda (s a e ev) (str2 s a (lambda (x p) (regex-matches? x p (flags-arg a 1) #:full? #t)))))
(def! 'substring  #:min 1 #:max 2 (lambda (s a e ev) (do-substring s a)))
(def! 'replace    #:min 2 #:max 2 (lambda (s a e ev) (str3 s a string-replace)))
(def! 'replaceMatches #:min 2 #:max 3
      (lambda (s a e ev) (str3 s a (lambda (x p r) (regex-replace x p r (flags-arg a 2))))))
(def! 'split  #:min 1 #:max 1 (lambda (s a e ev) (let ([x (str1 s)] [p (str1 (car a))])
                                                   (if (and x p) (string-split x p #:trim? #f) '()))))
;; join: empty input -> empty result (per spec; SQL-on-FHIR's null columns rely on it)
(def! 'join   #:max 1 (lambda (s a e ev)
                        (if (null? s) '()
                            (list (string-join (map item->string s) (if (null? a) "" (or (str1 (car a)) "")))))))
(def! 'escape   #:min 1 #:max 1 (lambda (s a e ev) (str2 s a escape-str)))
(def! 'unescape #:min 1 #:max 1 (lambda (s a e ev) (str2 s a unescape-str)))
(def! 'encode   #:min 1 #:max 1 (lambda (s a e ev) (str2 s a encode-str)))
(def! 'decode   #:min 1 #:max 1 (lambda (s a e ev) (str2 s a decode-str)))

;; math ----------------------------------------------------------------------------------------
(def! 'abs (lambda (s a e ev)
             (if (null? s) '()
                 (let ([x (item->system (car s))])
                   (cond [(fp-quantity? x) (list (fp-quantity (dec-abs (fp-quantity-value x))
                                                              (fp-quantity-unit x) #f))]
                         [(as-decimal (car s)) => (lambda (d) (list (dec-abs d)))] [else '()])))))
;; truncate / floor / ceiling answer an Integer (N1: `: Integer`; they answered a Decimal of scale 0)
(def! 'truncate (lambda (s a e ev) (num-d1 s trunc)))
(def! 'floor    (lambda (s a e ev) (num-d1 s floor)))
(def! 'ceiling  (lambda (s a e ev) (num-d1 s ceiling)))
(def! 'round    #:max 1 (lambda (s a e ev) (num1 s (lambda (d) (decimal-round d (round-precision a))))))
(def! 'sqrt (lambda (s a e ev) (num-flo1 s (lambda (x) (and (>= x 0) (sqrt x))))))
(def! 'exp  (lambda (s a e ev) (num-flo1 s exp)))
(def! 'ln   (lambda (s a e ev) (num-flo1 s (lambda (x) (and (> x 0) (log x))))))
(def! 'log  #:min 1 #:max 1 (lambda (s a e ev) (num-flo2 s a (lambda (x b) (and (> x 0) (> b 0) (/ (log x) (log b)))))))
(def! 'power #:min 1 #:max 1 (lambda (s a e ev) (num-flo2 s a (lambda (x b) (let ([r (expt x b)]) (and (real? r) r))))))

;; tree / types / utility ----------------------------------------------------------------------
(def! 'children    (lambda (s a e ev) (append-map node-children s)))
(def! 'descendants (lambda (s a e ev) (let loop ([xs (append-map node-children s)] [acc '()])
                                        (if (null? xs) (reverse acc)
                                            (loop (append (node-children (car xs)) (cdr xs)) (cons (car xs) acc))))))
;; the type functions read their argument as a type specifier, not a value: the IR's lowering
;; reads it once (a Symbol, or #f when the argument is no type specifier) and calls the cores
(def! 'ofType #:lazy? #t #:min 1 #:max 1 (lambda (s a e ev) (of-type-core s (ast->type/maybe (car a)))))
(def! 'is     #:lazy? #t #:min 1 #:max 1 (lambda (s a e ev) (is-core s (ast->type/maybe (car a)))))
(def! 'as     #:lazy? #t #:min 1 #:max 1 (lambda (s a e ev) (as-core s (ast->type/maybe (car a)))))
;; of-type-core / is-core / as-core : Coll Symbol|#f -> Coll   ofType(t), is(t), as(t)
(define (of-type-core s t*) (let ([t (checked-type t*)]) (filter (lambda (x) (item-of-type? x t)) s)))
;; of-type-core/fast : the same, a node's answer remembered by its type (the catalogue's variant)
(define (of-type-core/fast s t*) (let ([t (checked-type t*)]) (if (null? s) '() (filter (item-of-type-tester t) s))))
(define (is-core s t)
  (unless t (fp-error 'semantic "expected a type specifier"))
  (define x (sing s))
  (cond [(eq? x 'empty) '()]
        [(known-type? t) (list (item-is? x t))]
        [else (list #f)]))    ; unresolvable type -> false (not an error)
(define (as-core s t*)
  (when (> (length s) 1) (fp-error 'execution "as() requires a singleton input"))
  (let ([t (checked-type t*)]) (filter (lambda (x) (item-of-type? x t)) s)))
(def! 'type   (lambda (s a e ev) (map (lambda (x) (let-values ([(ns nm) (type-info-of x)])
                                                    (make-typeinfo ns nm))) s)))
(def! 'trace  #:lazy? #t #:min 1 #:max 2 (lambda (s a e ev) s))  ; no-op passthrough
;; hasValue(): "the input collection contains a single value which is a FHIR primitive, and it
;; has a primitive value". Of several items it is false (it answered for the first of them).
(def! 'hasValue (lambda (s a e ev) (bool-coll (and (pair? s) (null? (cdr s)) (primitive-type? (car s)) (not (value-less? (car s)))))))
(def! 'getValue (lambda (s a e ev) (if (and (pair? s) (primitive-type? (car s))) (list (item->system (car s))) s)))
(def! 'extension #:min 1 #:max 1 (lambda (s a e ev)
      (define url (str1 (car a)))
      (append-map (lambda (x) (filter (lambda (ex) (equal? (ext-url ex) url)) (get-extensions x))) s)))
;; hasExtension(url): does the input carry an extension with this url? Not in the FHIRPath spec
;; proper but used by FHIR-published SearchParameters (US Core `item-subject`) and supported by the
;; reference engines; = extension(url).exists(), empty on an empty input.
(def! 'hasExtension #:min 1 #:max 1 (lambda (s a e ev)
      (define url (str1 (car a)))
      (if (null? s) '()
          (bool-coll (for/or ([x (in-list s)])
                       (for/or ([ex (in-list (get-extensions x))]) (equal? (ext-url ex) url)))))))
(def! 'defineVariable #:lazy? #t #:min 1 #:max 2
      (lambda (s a e ev)
        (define name (str1 (ev (car a) s (env-clone-vars e))))     ; name/value args are own scopes
        (when (or (not name) (system-var? name) (env-var-bound? e name))
          (fp-error 'semantic (format "cannot define variable ~s" name)))
        (define val (if (>= (length a) 2) (ev (cadr a) s (env-clone-vars (env-with-this e s))) s))
        (env-define-var e name val)        ; mutate the shared scope; visible downstream
        s))
;; system-var? : String -> Boolean   a name defineVariable may not take
(define (system-var? n)
  (and (member n '("context" "resource" "rootResource" "ucum" "sct" "loinc" "this" "index" "total")) #t))
(def! 'aggregate #:lazy? #t #:min 1 #:max 2
      (lambda (s a e ev)
        (define init (if (>= (length a) 2) (ev (cadr a) s e) '()))
        (for/fold ([total init] #:result total) ([x s] [i (in-naturals)])
          (ev (car a) (list x) (env-with-total (proj-env e x i) total)))))
;; resolve() — follow References/reference-strings to contained resources (#id) in the root resource
(def! 'resolve (lambda (s a e ev) (append-map (lambda (x) (resolve-one x e)) s)))
;; ---- terminology ----------------------------------------------------------------------------
;; %terminologies.expand/validateVS/translate — the subject is the injected terminology handle.
;; tx-subject : Coll Symbol -> tx-service
(define (tx-subject s who)
  (cond [(and (pair? s) (null? (cdr s)) (tx-service? (car s))) (car s)]
        [else (fp-error 'execution (format "~a() requires %terminologies" who))]))
;; tx-params : Coll -> Hash   a Parameters resource argument -> name -> value (or values)
(define (tx-params coll)
  (define it (and (pair? coll) (null? (cdr coll)) (car coll)))
  (cond [(and (fhir? it) (eq? (fhir-type it) 'Parameters))
         (for/hash ([(k vs) (in-hash (parameters->inputs (node->jsexpr it)))])
           (values k (if (and (pair? vs) (null? (cdr vs))) (car vs) vs)))]
        [else (hash)]))
;; tx-coded : Coll -> (values String|#f Jsexpr|#f Jsexpr|#f)
;; a coded argument as (code coding codeable-concept): a Coding, a CodeableConcept, or a code string
(define (tx-coded coll)
  (define it (and (pair? coll) (null? (cdr coll)) (car coll)))
  (cond [(and (fhir? it) (eq? (fhir-type it) 'Coding)) (values #f (node->jsexpr it) #f)]
        [(and (fhir? it) (eq? (fhir-type it) 'CodeableConcept)) (values #f #f (node->jsexpr it))]
        [else (values (str1 coll) #f #f)]))
(def! 'expand #:min 1 #:max 2
      (lambda (s a e ev)
        ((tx-service-expand (tx-subject s 'expand)) (str1 (car a)) #f
                                                   (if (pair? (cdr a)) (tx-params (cadr a)) (hash)))))
(def! 'validateVS #:min 2 #:max 3
      (lambda (s a e ev)
        (define-values (code coding cc) (tx-coded (cadr a)))
        (define system (and (pair? (cddr a)) (str1 (caddr a))))
        ((tx-service-validate (tx-subject s 'validateVS)) (str1 (car a)) code system
                                                         #:coding coding #:codeable-concept cc)))
(def! 'translate #:min 2 #:max 3
      (lambda (s a e ev)
        (define-values (code coding cc) (tx-coded (cadr a)))
        (define first-coding (or coding (and cc (let ([cs (hash-ref cc 'coding '())]) (and (pair? cs) (car cs))))))
        (define system (or (and (pair? (cddr a)) (str1 (caddr a))) (and first-coding (hash-ref first-coding 'system #f))))
        ((tx-service-translate (tx-subject s 'translate)) (str1 (car a))
                                                          (or code (and first-coding (hash-ref first-coding 'code #f)))
                                                          system)))
;; memberOf(valueset) — FHIR's function: is the one code, Coding or CodeableConcept in the value
;; set? "If the valueset cannot be resolved as a uri to a value set, or the input is empty or has
;; more than one value, the return value is empty." Answered by the terminology service the caller
;; gave as %terminologies (there is no other way to see a value set from here); without one it is
;; an error that says so. Where the service cannot say — the value set is not there, or rests on
;; a code system whose content is not — the answer is empty, not false.
(def! 'memberOf #:min 1 #:max 1
      (lambda (s a e ev)
        (define tx (let ([x (with-handlers ([exn:fail? (lambda (_) #f)]) (env-lookup-external e "terminologies"))])
                     (and (pair? x) (tx-service? (car x)) (car x))))
        (unless tx
          (fp-error 'semantic "memberOf() is not implemented here: FHIR's memberOf() needs a terminology service (give one as %terminologies)"))
        (define url (str1 (car a)))
        (cond
          [(or (null? s) (pair? (cdr s)) (not url)) '()]
          [else
           (define-values (code coding cc) (tx-coded s))
           ;; membership is of the code: a display that is not the code system's own makes no difference
           (define (bare c) (hash-remove c 'display))
           (define result
             (parameter-named (with-handlers ([exn:fail? (lambda (_) #f)])
                                ((tx-service-validate tx) url code #f
                                                          #:coding (and coding (bare coding))
                                                          #:codeable-concept (and cc (hash-set cc 'coding (map bare (hash-ref cc 'coding '()))))))
                              "result"))
           (cond [(not result) '()]
                 [(eq? (hash-ref result 'valueBoolean #f) #t) (list #t)]
                 [(value-set-decidable? tx url) (list #f)]
                 [else '()])])))
;; weight() — the item weight of each code or Coding of the input (weight.rkt has the rule and
;; where it is from): the element's own, else the form's (`%questionnaire`, when the caller gave
;; one), else the code system's. An item that is neither, or for which no weight is stated, adds
;; nothing; a Coding whose code system is not at hand is an error, as is one the form gives two
;; weights (the same coding weighted differently in two questions: which question the value
;; answers is not known here).
(def! 'weight #:min 0 #:max 0
      (lambda (s a e ev)
        (define form
          (let ([x (with-handlers ([exn:fail? (lambda (_) #f)]) (env-lookup-external e "questionnaire"))])
            (and (pair? x) (fhir? (car x)) (eq? (fhir-type (car x)) 'Questionnaire) (form-json (car x)))))
        (define (number-item n)
          (if (exact-integer? n) (integer->decimal n) (or (parse-decimal (number->string n)) (integer->decimal 0))))
        (append*
         (for/list ([x (in-list s)])
           (define own
             (cond [(fhir? x) (extension-weight (node->jsexpr x))]
                   [(primitive-type? x) (extension-weight (hasheq 'extension (map node->jsexpr (filter fhir? (element-extension x)))))]
                   [else #f]))
           (cond
             [own (list (number-item own))]
             [(and (fhir? x) (eq? (fhir-type x) 'Coding))
              (define j (node->jsexpr x))
              (define system (hash-ref j 'system #f))
              (define code (hash-ref j 'code #f))
              (define in-form (if (and form (string? code)) (form-weights form system code) '()))
              (cond
                [(not (string? code)) '()]
                [(and (pair? in-form) (pair? (cdr in-form)))
                 (fp-error 'execution (format "weight(): the questionnaire gives ~a|~a several weights (~a)"
                                              (or system "") code (string-join (map number->string in-form) ", ")))]
                [(pair? in-form) (list (number-item (car in-form)))]
                [(not (string? system)) '()]
                [else
                 (define w (code-system-weight system code))
                 (cond [(eq? w 'unresolved)
                        (fp-error 'execution (format "weight(): the code system ~a is not at hand, and nothing else states a weight for ~a" system code))]
                       [w (list (number-item w))]
                       [else '()])])]
             [else '()])))))
;; form-json : Questionnaire node -> jsexpr   written once a node
(define form-jsons (make-weak-hasheq))
(define (form-json node)
  (or (hash-ref form-jsons node #f)
      (let ([j (node->jsexpr node)]) (hash-set! form-jsons node j) j)))
;; subsumes(code) / subsumedBy(code) — FHIR's functions over a Coding or CodeableConcept and the
;; terminology service given as %terminologies: true when a coding of the input is equivalent to,
;; or subsumes (is subsumed by), a coding of the argument in the same code system. "If either the
;; input or the argument are empty, the result is empty"; codings of different systems have no
;; well-defined relationship, an error; a pair the service cannot decide (a code it does not know)
;; leaves the answer empty unless another pair says true.
(define (codings-of coll)
  (for*/list ([it (in-list coll)]
              #:when (fhir? it)
              [c (in-list (case (fhir-type it)
                            [(Coding) (list (node->jsexpr it))]
                            [(CodeableConcept) (hash-ref (node->jsexpr it) 'coding '())]
                            [else '()]))]
              #:when (and (string? (hash-ref c 'system #f)) (string? (hash-ref c 'code #f))))
    c))
(define (subsumption name wanted)
  (lambda (s a e ev)
    (define tx (let ([x (with-handlers ([exn:fail? (lambda (_) #f)]) (env-lookup-external e "terminologies"))])
                 (and (pair? x) (tx-service? (car x)) (tx-service-subsumes (car x)) (car x))))
    (unless tx
      (fp-error 'semantic (format "~a() is not implemented here: FHIR's ~a() needs a terminology service that answers subsumption (give one as %terminologies)" name name)))
    (define sources (codings-of s))
    (define targets (codings-of (car a)))
    (cond
      [(or (null? sources) (null? targets)) '()]
      [else
       (define pairs (for*/list ([x (in-list sources)] [y (in-list targets)]
                                 #:when (equal? (hash-ref x 'system) (hash-ref y 'system)))
                       (cons x y)))
       (when (null? pairs)
         (fp-error 'execution (format "~a(): the codings are of different code systems, between which subsumption is not defined" name)))
       (define outcomes
         (for/list ([p (in-list pairs)])
           ((tx-service-subsumes tx) (hash-ref (car p) 'system) (hash-ref (car p) 'code) (hash-ref (cdr p) 'code)
                                     (hash-ref (car p) 'version #f))))
       (cond [(for/or ([o (in-list outcomes)]) (member o wanted)) (list #t)]
             [(memq #f outcomes) '()]
             [else (list #f)])])))
(def! 'subsumes #:min 1 #:max 1 (subsumption 'subsumes (list (code:concept-subsumption-outcome "equivalent") (code:concept-subsumption-outcome "subsumes"))))
(def! 'subsumedBy #:min 1 #:max 1 (subsumption 'subsumedBy (list (code:concept-subsumption-outcome "equivalent") (code:concept-subsumption-outcome "subsumed-by"))))

;; parameter-named : Coll|any string -> jsexpr|#f   the named parameter of a Parameters answer
(define (parameter-named answer name)
  (define node (cond [(and (pair? answer) (fhir? (car answer))) (car answer)] [(fhir? answer) answer] [else #f]))
  (and node
       (for/first ([p (in-list (hash-ref (node->jsexpr node) 'parameter '()))] #:when (equal? (hash-ref p 'name #f) name)) p)))
;; value-set-decidable? : tx-service string -> boolean   can the service say a code is NOT in the
;; value set: it expands to something, and the expansion is not marked as open (a value set nothing
;; defines expands to nothing; one resting on a code system that is not here is "unclosed")
(define (value-set-decidable? tx url)
  (define expansion
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (let ([x ((tx-service-expand tx) url #f (hash))])
        (cond [(and (pair? x) (fhir? (car x))) (hash-ref (node->jsexpr (car x)) 'expansion #f)]
              [(fhir? x) (hash-ref (node->jsexpr x) 'expansion #f)]
              [else #f]))))
  (and (hash? expansion)
       (pair? (hash-ref expansion 'contains '()))
       (not (for/or ([x (in-list (hash-ref expansion 'extension '()))])
              (equal? (hash-ref x 'url #f) (extension-definition-url ext:valueset-unclosed))))))
(def! 'conformsTo #:min 1 #:max 1
      (lambda (s a e ev)
        (define url (str1 (car a)))
        ;; the profile's type is its url's last step; a url with none ('', '/') names no type (it
        ;; was `last` of nothing: a crash of the host, found by tests/traits-test.rkt)
        (define steps (if url (string-split url "/") '()))
        (define tn (and (pair? steps) (string->symbol (last steps))))
        (cond [(null? s) '()]
              [(not (and tn (known-type? tn))) (fp-error 'semantic "conformsTo: unknown profile")]
              [else (list (and (for/and ([x (in-list s)]) (item-is? x tn)) #t))])))

;; R5: sort / precision / boundaries / comparable ----------------------------------------------
(def! 'sort #:lazy? #t #:min 0 #:max 20
      (lambda (s a e ev)
        (if (null? a)
            (sort s (lambda (x y) (< (sys-cmp x y) 0)))
            (sort s (lambda (x y) (< (keys-cmp a x y e ev) 0))))))
(def! 'precision (lambda (s a e ev)
                   (if (null? s) '()
                       (let ([v (item->system (car s))])
                         (cond [(fp-decimal? v) (list (decimal-precision v))]
                               [(value->moment v) => (lambda (m) (list (moment-precision-digits m)))]
                               [else '()])))))
(def! 'lowBoundary  #:max 1 (lambda (s a e ev) (boundary s a #t)))
(def! 'highBoundary #:max 1 (lambda (s a e ev) (boundary s a #f)))
(def! 'comparable   #:min 1 #:max 1
      (lambda (s a e ev)
        (cond [(or (null? s) (null? (car a))) '()]
              [else (define qa (item->system (car s))) (define qb (item->system (car (car a))))
                    (list (and (fp-quantity? qa) (fp-quantity? qb)
                               (not (eq? (quantity-compare qa qb) 'empty))))])))

;; aggregates beyond N1 (the current build, STU): sum, min, max, avg over items of one type ---------
(def! 'sum (lambda (s a e ev) (if (null? s) '() (aggregate-of 'sum s (lambda (acc x) (apply-binop '+ acc x))))))
(def! 'min (lambda (s a e ev) (if (null? s) '() (aggregate-of 'min s (lambda (acc x) (if (equal? (apply-binop '< x acc) '(#t)) x acc))))))
(def! 'max (lambda (s a e ev) (if (null? s) '() (aggregate-of 'max s (lambda (acc x) (if (equal? (apply-binop '> x acc) '(#t)) x acc))))))
(def! 'avg
      (lambda (s a e ev)
        (cond [(null? s) '()]
              [else (define total (aggregate-of 'avg s (lambda (acc x) (apply-binop '+ acc x))))
                    (define t (item->system (car total)))
                    (define as-dec (if (fp-quantity? t) total (list (as-decimal (car total)))))
                    (apply-binop '/ as-dec (list (integer->decimal (length s))))])))

;; aggregate-of : Symbol Coll (Coll Coll -> Coll) -> Coll
;; fold `step` over the items as one-item collections; the items SHALL be of one type (an Integer
;; among Decimals is one; the specification throws otherwise), and of a type the aggregate takes
(define (aggregate-of who s step)
  (define kinds (remove-duplicates (map (lambda (x) (item-system-type x)) s)))
  (define allowed (case who
                    [(sum) '(Integer Long Decimal Quantity)]
                    [(avg) '(Integer Long Decimal Quantity)]
                    [else '(Integer Long Decimal Quantity Date DateTime Time String)]))
  (unless (and (= (length kinds) 1) (memq (car kinds) allowed))
    (fp-error 'execution (format "~a() needs items of one type among ~a, not ~a" who
                                 (string-join (map symbol->string allowed) ", ")
                                 (string-join (map (lambda (k) (if k (symbol->string k) "complex")) kinds) " and "))))
  (for/fold ([acc (list (car s))]) ([x (in-list (cdr s))]) (step acc (list x))))

;; ---- projection -----------------------------------------------------------------------------
;; proj-env : Env Item Nat -> Env
;; the env of one projected item: $this/$index bound, and its own variable scope (a
;; defineVariable inside the projection stays local)
(define (proj-env e x i) (env-with-item (env-clone-vars e) x i))

;; filter-where : Coll ast Env Evaluator -> Coll   the items whose criterion is true
(define (filter-where s crit e ev)
  (for/list ([x s] [i (in-naturals)] #:when (eq? #t (as-sys (ev crit (list x) (proj-env e x i))))) x))

;; repeat-proj : Coll ast Env Evaluator -> Coll
;; repeat(projection): apply the projection again and again until no new items appear. The result
;; is the projected items (NOT the seed), deduplicated, in discovery order.
(define (repeat-proj s crit e ev)
  (let loop ([current s] [seen '()] [out '()])
    (define proj (append-map (lambda (x i) (ev crit (list x) (proj-env e x i)))
                             current (range (length current))))
    (define fresh (dedup= (filter (lambda (n) (not (member-of? n seen))) proj)))  ; distinct new items
    (if (null? fresh) (reverse out)
        (loop fresh (append fresh seen) (append (reverse fresh) out)))))

;; repeat-all : Coll ast Env Evaluator -> Coll
;; repeatAll(projection): every level's projected items, duplicates kept, in discovery order. A
;; projection that keeps finding items (`'abc'.repeatAll('x')`) is stopped (the specification: an
;; implementation SHOULD guard against infinite loops).
(define repeat-all-limit 100000)
(define (repeat-all s crit e ev)
  (let loop ([current s] [out '()] [n 0])
    (define proj (append-map (lambda (x) (ev crit (list x) (proj-env e x 0))) current))
    (define n* (+ n (length proj)))
    (cond [(null? proj) (reverse out)]
          [(> n* repeat-all-limit)
           (fp-error 'execution (format "repeatAll() found more than ~a items: does its projection keep finding the same ones?" repeat-all-limit))]
          [else (loop proj (append (reverse proj) out) n*)])))

;; member-of? / dedup= : the set functions' `=`, one definition (equality.rkt; operators.rkt's `|`
;; and `in` use the same)
(define member-of? member=?)
(define dedup= distinct=)

;; ---- strings --------------------------------------------------------------------------------
;; flags-arg : Args Nat -> String | #f   the optional regex flags argument at position k
(define (flags-arg a k) (and (> (length a) k) (str1 (list-ref a k))))
;; str-op : Coll (String -> X) -> Coll   f over the subject string; empty when there is none
(define (str-op s f) (let ([x (str1 s)]) (if x (list (f x)) '())))
;; str2 : Coll Args (String String -> X) -> Coll   f over the subject and one string argument
(define (str2 s a f) (let ([x (str1 s)] [p (str1 (car a))]) (if (and x p) (list (f x p)) '())))
;; str3 : Coll Args (String String String -> X) -> Coll   f over the subject and two string arguments
(define (str3 s a f)
  (let ([x (str1 s)] [p (str1 (car a))] [r (str1 (cadr a))]) (if (and x p r) (list (f x p r)) '())))
;; index-of-substring : String String -> Integer   the first position of p in x, -1 when absent
(define (index-of-substring x p)
  (let loop ([i 0]) (cond [(> (+ i (string-length p)) (string-length x)) -1]
                          [(string=? (substring x i (+ i (string-length p))) p) i]
                          [else (loop (add1 i))])))
;; last-index-of-substring : String String -> Integer   the last position of p in x, -1 when absent
(define (last-index-of-substring x p)
  (let loop ([i (- (string-length x) (string-length p))])
    (cond [(< i 0) -1]
          [(string=? (substring x i (+ i (string-length p))) p) i]
          [else (loop (sub1 i))])))
;; do-substring : Coll Args -> Coll   substring(start [, length]); empty when start is outside
(define (do-substring s a)
  (define x (str1 s))
  (cond [(not x) '()]
        [else (define start (int1 (car a))) (define len (and (>= (length a) 2) (int1 (cadr a))))
              (cond [(not start) '()]
                    [(or (< start 0) (>= start (string-length x))) '()]
                    [else (define end (if len (min (string-length x) (+ start len)) (string-length x)))
                          (list (substring x start (max start end)))])]))

;; ---- conversions ----------------------------------------------------------------------------
;; A Converter is (Item -> SystemValue | 'no): the converted value, or 'no when the item does not
;; convert. conv wraps one as toX(), converts as convertsToX().
;; conv : Coll Converter -> Coll
(define (conv s f) (if (null? s) '() (let ([r (f (sing s))]) (if (eq? r 'no) '() (list r)))))
;; converts : Coll Converter -> Coll
(define (converts s f) (if (null? s) '() (list (not (eq? (f (sing s)) 'no)))))

;; ->integer : Converter

(define (->integer x)
  (define v (item->system x))
  (cond [(exact-integer? v) v] [(fp-long? v) (fp-long-v v)]
        [(boolean? v) (if v 1 0)]
        [(and (string? v) (regexp-match? #px"^[+-]?[0-9]+$" v)) (string->number v)]   ; N1: (\+|-)?\d+
        [else 'no]))
;; ->long : Converter   an integer that fits 64 bits, as a Long
(define (->long x)
  (define n (->integer x))
  (if (and (exact-integer? n) (<= (- (expt 2 63)) n (sub1 (expt 2 63)))) (fp-long n) 'no))
;; ->decimal : Converter
(define (->decimal x)
  (define v (item->system x))
  (cond [(fp-decimal? v) v] [(exact-integer? v) (integer->decimal v)] [(fp-long? v) (integer->decimal (fp-long-v v))]
        [(boolean? v) (integer->decimal (if v 1 0))]
        ;; N1: (\+|-)?\d+(\.\d+)? — no exponent (parse-decimal reads one: it reads FHIR JSON too)
        [(and (string? v) (regexp-match? #px"^[+-]?[0-9]+(?:[.][0-9]+)?$" v)) (parse-decimal v)]
        [else 'no]))
;; ->boolean : Converter
(define (->boolean x)
  (define v (item->system x))
  (cond [(boolean? v) v]
        [(exact-integer? v) (cond [(= v 1) #t] [(= v 0) #f] [else 'no])]
        [(fp-decimal? v) (let ([r (decimal->exact v)]) (cond [(= r 1) #t] [(= r 0) #f] [else 'no]))]
        [(string? v) (cond [(member (string-downcase v) '("true" "t" "yes" "y" "1" "1.0")) #t]
                           [(member (string-downcase v) '("false" "f" "no" "n" "0" "0.0")) #f] [else 'no])]
        [else 'no]))
;; ->quantity : Converter
(define (->quantity x)
  (define v (item->system x))
  (cond [(fp-quantity? v) v]
        [(fp-decimal? v) (make-quantity v "1")]
        [(exact-integer? v) (make-quantity (integer->decimal v) "1")]
        [(boolean? v) (make-quantity (integer->decimal (if v 1 0)) "1")]
        ;; "1", "1.0", "4 'mg'" (UCUM quoted), or "1 day" (calendar word — bare word must be calendar)
        [(string? v) (let ([m (regexp-match #px"^(-?[0-9]+(?:[.][0-9]+)?)(?:\\s+(?:'([^']*)'|([A-Za-z]+)))?$" v)])
                       (cond [(not m) 'no]
                             [(caddr m) (make-quantity (parse-decimal (cadr m)) (caddr m))]        ; quoted UCUM
                             [(and (cadddr m) (calendar-unit? (cadddr m))) (make-quantity (parse-decimal (cadr m)) (cadddr m))]
                             [(cadddr m) 'no]                                                       ; bare non-calendar word invalid
                             [else (make-quantity (parse-decimal (cadr m)) "1")]))]
        [else 'no]))

;; ->date : Converter   a DateTime truncates to its date
(define (->date x)
  (define v (item->system x))
  (cond [(and (moment? v) (eq? (moment-kind v) 'date)) v]
        [(and (moment? v) (eq? (moment-kind v) 'dateTime))
         (moment 'date (moment-year v) (moment-month v) (moment-day v) #f #f #f #f #f 3)]
        [(string? v) (let ([m (parse-fp-date (strip@ v))]) (if (and m (not (calendar-problem m))) m 'no))]
        [else 'no]))
;; ->datetime : Converter
(define (->datetime x)
  (define v (item->system x))
  (cond [(and (moment? v) (memq (moment-kind v) '(date dateTime))) v]
        [(string? v) (let ([m (parse-fp-datetime (strip@ v))]) (if (and m (not (calendar-problem m))) m 'no))]
        [else 'no]))
;; ->time : Converter
(define (->time x)
  (define v (item->system x))
  (cond [(and (moment? v) (eq? (moment-kind v) 'time)) v]
        [(string? v) (or (parse-fp-time (strip@ (strip-T v))) 'no)]
        [else 'no]))
;; strip@ / strip-T : String -> String   a literal's leading `@` / `T`, dropped
(define (strip@ s) (if (and (> (string-length s) 0) (char=? (string-ref s 0) #\@)) (substring s 1) s))
(define (strip-T s) (if (and (> (string-length s) 0) (char=? (string-ref s 0) #\T)) (substring s 1) s))

;; ---- date/time components (beyond N1: the current build, STU) -------------------------------
;; component : Symbol (Moment -> X|#f) -> Fn proc   the component of a singleton Date/DateTime/Time
;; of the kinds given; empty when it is absent or the item is another kind
(define (component kinds f)
  (lambda (s a e ev)
    (define x (sing s))
    (define m (and (not (eq? x 'empty)) (value->moment (item->system x))))
    (define v (and m (memq (moment-kind m) kinds) (f m)))
    (if v (list v) '())))
(def! 'yearOf   (component '(date dateTime) moment-year))
(def! 'monthOf  (component '(date dateTime) (lambda (m) (and (>= (moment-prec m) 2) (moment-month m)))))
(def! 'dayOf    (component '(date dateTime) (lambda (m) (and (>= (moment-prec m) 3) (moment-day m)))))
(def! 'hourOf   (component '(dateTime time) (lambda (m) (moment-hour m))))
(def! 'minuteOf (component '(dateTime time) (lambda (m) (and (moment-hour m) (moment-minute m)))))
(def! 'secondOf (component '(dateTime time) (lambda (m) (and (moment-minute m) (moment-second m)))))
(def! 'millisecondOf
      (component '(dateTime time)
                 (lambda (m) (and (moment-second m)
                                  (let ([f (moment-frac m)])
                                    (if f (string->number (substring (string-append f "00") 0 3)) 0))))))
(def! 'timezoneOffsetOf
      (component '(dateTime) (lambda (m) (and (moment-tzmin m) (let ([h (/ (moment-tzmin m) 60)])
                                                                  (fp-decimal h (if (integer? h) 1 2)))))))
(def! 'dateOf
      (component '(date dateTime)
                 (lambda (m) (moment 'date (moment-year m) (moment-month m) (moment-day m) #f #f #f #f #f
                                     (min 3 (moment-prec m))))))
(def! 'timeOf
      (component '(dateTime)
                 (lambda (m) (and (moment-hour m)
                                  (moment 'time #f #f #f (moment-hour m) (moment-minute m) (moment-second m)
                                          (moment-frac m) #f (moment-prec m))))))

;; ---- date and time intervals (FHIRPath 3.0.0, STU) -----------------------------------------
;; duration(value, precision) is the number of WHOLE calendar periods from the input to the value,
;; difference(value, precision) the number of BOUNDARIES crossed (weeks start on Sunday); both
;; negative when the input is after the value, empty when either is empty or of less precision than
;; asked, an error for several items, items of different kinds or a precision the kind does not
;; take. A precision of hour or finer compares instants (timezones normalized when both have one).
;; A Precision is one of the strings below; its rank is the moment precision it needs
;; (1 year … 6 second, 7: a second with a fraction).
(define interval-ranks
  (hash "year" 1 "month" 2 "week" 3 "day" 3 "hour" 4 "minute" 5 "second" 6 "millisecond" 7))
(define (interval-precisions kind)
  (case kind
    [(date) '("year" "month" "week" "day")]
    [(time) '("hour" "minute" "second" "millisecond")]
    [else '("year" "month" "week" "day" "hour" "minute" "second" "millisecond")]))
;; moment-rank : Moment -> 1..7   its precision, a fraction of a second counting as millisecond
(define (moment-rank m) (if (and (= (moment-prec m) 6) (moment-frac m)) 7 (moment-prec m)))
;; instant-ms : Moment -> Integer   milliseconds from a fixed origin, at UTC when it has a zone
(define (instant-ms m)
  (define day (if (moment-year m) (ymd->jdn (moment-year m) (or (moment-month m) 1) (or (moment-day m) 1)) 0))
  (+ (* day 86400000) (* 3600000 (or (moment-hour m) 0)) (* 60000 (or (moment-minute m) 0))
     (* 1000 (or (moment-second m) 0)) (frac->ms (moment-frac m))
     (- (* 60000 (or (moment-tzmin m) 0)))))
;; day-number : Moment -> Integer   the day of a date or dateTime, as written
(define (day-number m) (ymd->jdn (moment-year m) (or (moment-month m) 1) (or (moment-day m) 1)))
;; time-of-day : Moment -> (listof Integer)   hour, minute, second, ms as written (0 when absent)
(define (time-of-day m)
  (list (or (moment-hour m) 0) (or (moment-minute m) 0) (or (moment-second m) 0) (frac->ms (moment-frac m))))
;; lex< : (listof Integer) (listof Integer) -> Boolean
(define (lex< a b) (cond [(null? a) #f] [(< (car a) (car b)) #t] [(> (car a) (car b)) #f] [else (lex< (cdr a) (cdr b))]))
;; whole-periods : Moment Moment Precision -> Integer   duration from a to b, for a <= b
(define (whole-periods a b p)
  (define (months m) (+ (* 12 (moment-year m)) (or (moment-month m) 1)))
  (case p
    [("year") (- (- (moment-year b) (moment-year a))
                 (if (lex< (cons (or (moment-month b) 1) (cons (or (moment-day b) 1) (time-of-day b)))
                           (cons (or (moment-month a) 1) (cons (or (moment-day a) 1) (time-of-day a)))) 1 0))]
    [("month") (- (- (months b) (months a))
                  (if (lex< (cons (or (moment-day b) 1) (time-of-day b)) (cons (or (moment-day a) 1) (time-of-day a))) 1 0))]
    [("day") (- (- (day-number b) (day-number a)) (if (lex< (time-of-day b) (time-of-day a)) 1 0))]
    [("week") (quotient (whole-periods a b "day") 7)]
    [else (quotient (- (instant-ms b) (instant-ms a))
                    (case p [("hour") 3600000] [("minute") 60000] [("second") 1000] [else 1]))]))
;; boundaries : Moment Moment Precision -> Integer   difference from a to b (signed)
(define (boundaries a b p)
  (define (months m) (+ (* 12 (moment-year m)) (or (moment-month m) 1)))
  (define (week m) (floor (/ (+ (day-number m) 1) 7)))       ; the day number + 1 is a multiple of 7 on Sundays
  (define (in unit m) (floor (/ (instant-ms m) unit)))
  (case p
    [("year") (- (moment-year b) (moment-year a))]
    [("month") (- (months b) (months a))]
    [("week") (- (week b) (week a))]
    [("day") (- (day-number b) (day-number a))]
    [else (define unit (case p [("hour") 3600000] [("minute") 60000] [("second") 1000] [else 1]))
          (- (in unit b) (in unit a))]))
;; interval-function : (Moment Moment Precision -> Integer) Boolean -> fn-proc
(define (interval-function count signed?)
  (lambda (s args e ev)
    (define x (sing s))
    (define y (sing (car args)))
    (define p (str1 (cadr args)))
    (cond
      [(or (eq? x 'empty) (eq? y 'empty) (not p)) '()]
      [else
       (define a (value->moment (item->system x)))
       (define b (value->moment (item->system y)))
       (unless (and a b (eq? (moment-kind a) (moment-kind b)))
         (fp-error 'execution "duration() and difference() take two values of one kind: Date, DateTime or Time"))
       (unless (member p (interval-precisions (moment-kind a)))
         (fp-error 'execution (format "a ~a takes the precision ~a, not '~a'" (moment-kind a)
                                      (string-join (interval-precisions (moment-kind a)) ", ") p)))
       (cond
         [(or (< (moment-rank a) (hash-ref interval-ranks p)) (< (moment-rank b) (hash-ref interval-ranks p))) '()]
         [signed? (list (count a b p))]
         [(lex< (list (instant-ms b)) (list (instant-ms a))) (list (- (count b a p)))]
         [else (list (count a b p))])])))
(def! 'duration #:min 2 #:max 2 (interval-function whole-periods #f))
(def! 'difference #:min 2 #:max 2 (interval-function boundaries #t))

;; pathname([short]) : the direct path of each item within %rootResource, by element names and
;; indexers (`Observation.component[0].code[0].coding[0]`); with short true an element that is no
;; list in the resource has no indexer. An item computed rather than navigated to, or outside the
;; resource, has none and is left out. Found by identity: the node a navigation reaches is the one
;; the resource holds.
(def! 'pathname #:min 0 #:max 1
  (lambda (s args e ev)
    (define short? (and (pair? args) (eq? (truthy (car args)) #t)))
    (define root (root-resource e))
    (if (not root)
        '()
        (for*/list ([x (in-list s)] [p (in-value (path-to root x short?))] #:when p) p))))
;; path-to : Node Item Boolean -> String | #f
(define (path-to root target short?)
  (let search ([node root] [path (symbol->string (fhir-type root))])
    (cond
      [(eq? node target) path]
      [(fhir? node)
       (for*/or ([(k v) (in-hash (fhir-fields node))])
         (define name (symbol->string (element-name-of (fhir-type node) k)))
         (define items (if (list? v) v (list v)))
         (for/or ([it (in-list items)] [i (in-naturals)])
           (search it (if (and short? (not (list? v)))
                          (format "~a.~a" path name)
                          (format "~a.~a[~a]" path name i)))))]
      [else #f])))

;; ---- the clock ------------------------------------------------------------------------------
;; p2 : Nat -> String   two digits
(define (p2 n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))
;; today-moment / now-moment / timeofday-moment : -> Moment
(define (today-moment)
  (define d (seconds->date (current-seconds) #t))
  (parse-fp-date (format "~a-~a-~a" (date-year d) (p2 (date-month d)) (p2 (date-day d)))))
(define (now-moment)
  ;; LOCAL time with the real utc offset — now()/today()/timeOfDay() must read ONE clock
  ;; (spec: "the timezone offset of the evaluation environment"); mixing local and UTC made
  ;; `now() > today()` flip answers near a UTC day boundary
  (define d (seconds->date (current-seconds) #t))
  (define tz (date-time-zone-offset d))             ; seconds east of UTC
  (define a (abs (quotient tz 60)))
  (parse-fp-datetime (format "~a-~a-~aT~a:~a:~a~a~a:~a"
                             (date-year d) (p2 (date-month d)) (p2 (date-day d))
                             (p2 (date-hour d)) (p2 (date-minute d)) (p2 (date-second d))
                             (if (< tz 0) "-" "+") (p2 (quotient a 60)) (p2 (modulo a 60)))))
(define (timeofday-moment)
  (define d (seconds->date (current-seconds) #t))
  (parse-fp-time (format "~a:~a:~a" (p2 (date-hour d)) (p2 (date-minute d)) (p2 (date-second d)))))

;; ---- sort -----------------------------------------------------------------------------------
;; sys-cmp : Item Item -> -1 | 0 | 1   the natural order of two items of one kind; 0 across kinds
(define (sys-cmp x y)
  (define a (item->system x)) (define b (item->system y))
  (define da (as-decimal x)) (define db (as-decimal y))
  (cond [(and da db) (decimal-cmp da db)]
        [(and (string? a) (string? b)) (cond [(string<? a b) -1] [(string>? a b) 1] [else 0])]
        [(and (boolean? a) (boolean? b)) (cond [(eq? a b) 0] [b -1] [else 1])]
        [(and (value->moment a) (value->moment b))
         (let ([c (moment-compare (value->moment a) (value->moment b))]) (if (eq? c 'empty) 0 c))]
        [else 0]))
;; keys-cmp : (listof ast) Item Item Env Evaluator -> -1 | 0 | 1
;; the order of x and y under the sort keys in turn (`-key` descends; an empty key sorts first)
(define (keys-cmp keys x y e ev) (keys-cmp/dirs (map key-direction keys) x y e ev))
;; key-direction : ast -> (cons ast Boolean)   a sort key's expression and whether it descends:
;; `key desc` (3.0.0), or the older `-key`
(define (key-direction k)
  (cond [(fp-desc? k) (cons (fp-desc-key k) #t)]
        [(and (fp-unop? k) (eq? (fp-unop-op k) '-)) (cons (fp-unop-operand k) #t)]
        [else (cons k #f)]))
;; keys-cmp/dirs : (listof (cons Key Boolean)) Item Item Env Evaluator -> -1 | 0 | 1
;; keys-cmp over keys whose direction is read already (the IR's sort form); a Key is whatever
;; the evaluator runs
(define (keys-cmp/dirs keys x y e ev)
  (let loop ([ks keys])
    (cond [(null? ks) 0]
          [else
           (define desc? (cdar ks))
           (define inner (caar ks))
           (define kx (ev inner (list x) (env-with-item e x 0)))
           (define ky (ev inner (list y) (env-with-item e y 0)))
           ;; empty keys always sort first (not affected by ascending/descending)
           (cond
             [(and (null? kx) (null? ky)) (loop (cdr ks))]
             [(null? kx) -1]
             [(null? ky) 1]
             [else (define cc (sys-cmp (car kx) (car ky)))
                   (define c (if desc? (- cc) cc))
                   (if (= c 0) (loop (cdr ks)) c)])])))

;; moment-precision-digits : Moment -> Nat   precision(): the digits a temporal carries
(define (moment-precision-digits m0)
  (define m (value->moment m0))
  (cond
    [(not m) 0]
    [else
     (define base (case (moment-prec m)
                    [(1) 4] [(2) 6] [(3) 8]        ; year / year-month / date
                    [(4) (if (eq? (moment-kind m) 'time) 2 10)]
                    [(5) (if (eq? (moment-kind m) 'time) 4 12)]
                    [(6) (if (eq? (moment-kind m) 'time) 6 14)] [else 8]))
     (+ base (if (moment-frac m) (string-length (moment-frac m)) 0))]))

;; ---- escape / encode ------------------------------------------------------------------------
;; escape-str / unescape-str : String String -> String   for the "html" and "json" targets
(define (escape-str x kind)
  (case kind
    [("html") (fold-replace x '(("&" . "&amp;") ("<" . "&lt;") (">" . "&gt;") ("\"" . "&quot;") ("'" . "&#39;")))]
    [("json") (fold-replace x '(("\\" . "\\\\") ("\"" . "\\\"") ("\n" . "\\n") ("\r" . "\\r") ("\t" . "\\t")))]
    [else x]))
(define (unescape-str x kind)
  (case kind
    [("html") (fold-replace x '(("&quot;" . "\"") ("&#39;" . "'") ("&lt;" . "<") ("&gt;" . ">") ("&amp;" . "&")))]
    [("json") (fold-replace x '(("\\\"" . "\"") ("\\n" . "\n") ("\\r" . "\r") ("\\t" . "\t") ("\\\\" . "\\")))]
    [else x]))
;; fold-replace : String (listof (cons String String)) -> String   each pair replaced in turn
(define (fold-replace x pairs) (for/fold ([s x]) ([p (in-list pairs)]) (string-replace s (car p) (cdr p))))
;; encode-str / decode-str : String String -> String   for "base64", "urlbase64" and "hex"
(define (encode-str x kind)
  (case kind
    [("base64") (bytes->string/utf-8 (base64-encode (string->bytes/utf-8 x) #""))]
    [("urlbase64") (string-replace (string-replace (bytes->string/utf-8 (base64-encode (string->bytes/utf-8 x) #"")) "+" "-") "/" "_")]
    [("hex") (apply string-append (for/list ([b (in-bytes (string->bytes/utf-8 x))]) (~hex b)))]
    [else x]))
(define (decode-str x kind)
  (case kind
    [("base64") (bytes->string/utf-8 (base64-decode (string->bytes/utf-8 x)))]
    [("urlbase64") (bytes->string/utf-8 (base64-decode (string->bytes/utf-8 (string-replace (string-replace x "-" "+") "_" "/"))))]
    [("hex") (bytes->string/utf-8 (list->bytes (for/list ([i (in-range 0 (string-length x) 2)]) (string->number (substring x i (+ i 2)) 16))))]
    [else x]))
(define (~hex b) (let ([s (number->string b 16)]) (if (= (string-length s) 1) (string-append "0" s) s)))

;; ---- numbers --------------------------------------------------------------------------------
;; boundary : Coll Args Boolean -> Coll
;; lowBoundary/highBoundary — dispatch on the item's kind (temporal, quantity, or decimal)
(define (boundary s a low?)
  (if (null? s) '()
      (let* ([item (car s)] [sv (item->system item)]
             [digits (and (pair? a) (int1 (car a)))])
        (cond
          [(value->moment sv)   ; temporals default to maximum precision (full instant)
           => (lambda (m) (let ([r (moment-boundary m (or digits 17) low?)]) (if r (list r) '())))]
          [(fp-quantity? sv)
           (let ([db (dec-boundary (fp-quantity-value sv) (or digits 8) low?)])
             (if db (list (fp-quantity db (fp-quantity-unit sv) (fp-quantity-calendar? sv))) '()))]
          [(as-decimal item) => (lambda (d) (let ([db (dec-boundary d (or digits 8) low?)])
                                              (if db (list db) '())))]
          [else '()]))))

;; dec-boundary : Decimal Nat Boolean -> Decimal | #f   the boundary at `prec` digits
(define (dec-boundary d prec low?)
  (and (>= prec 0) (<= prec 28)
       (let* ([scale (decimal-precision d)]
              [half (/ 1 (* 2 (expt 10 scale)))]
              [val ((if low? - +) (decimal->exact d) half)]
              [f (expt 10 prec)])
         ;; a boundary whose magnitude is below one unit at the target precision collapses to zero
         (if (< (abs val) (/ 1 f))
             (fp-decimal 0 prec)
             (fp-decimal (/ ((if low? floor ceiling) (* val f)) f) prec)))))

;; num1 : Coll (Decimal -> X) -> Coll   f over the singleton as a Decimal
(define (num1 s f)
  (if (null? s) '()
      (let ([d (as-decimal (sing s))]) (if d (list (f d)) '()))))
;; dec-abs : Decimal -> Decimal
(define (dec-abs d) (if (< (decimal->exact d) 0) (neg d) d))
;; num-d1 : Coll (Rational -> X) -> Coll   f over the singleton's exact value
(define (num-d1 s f)
  (if (null? s) '() (let ([d (as-decimal (sing s))]) (if d (list (f (decimal->exact d))) '()))))
;; round-precision : Args -> Nat   round()'s digits: 0 when absent, an error when negative (N1)
(define (round-precision a)
  (define n (and (pair? a) (int1 (car a))))
  (cond [(not n) 0]
        [(< n 0) (fp-error 'execution (format "round(): the precision must be 0 or more, not ~a" n))]
        [else n]))
;; num-flo1 : Coll (Flonum -> Real | #f) -> Coll   f in floating point, back to a Decimal
(define (num-flo1 s f)
  (if (null? s) '()
      (let ([d (as-decimal (car s))])
        (if d (let ([r (f (exact->inexact (decimal->exact d)))]) (if (and r (real? r)) (list (flo->dec r)) '())) '()))))
;; num-flo2 : Coll Args (Flonum Flonum -> Real | #f) -> Coll   the two-argument form
(define (num-flo2 s a f)
  (if (or (null? s) (null? (car a))) '()
      (let ([d (as-decimal (car s))] [b (as-decimal (car (car a)))])
        (if (and d b)
            (let ([r (f (exact->inexact (decimal->exact d)) (exact->inexact (decimal->exact b)))])
              (if (and r (real? r)) (list (flo->dec r)) '())) '()))))
;; neg : Decimal -> Decimal   negated, same scale
(define (neg d) (fp-decimal (- (decimal->exact d)) (decimal-precision d)))
;; trunc : Rational -> Integer   toward zero
(define (trunc r) (if (< r 0) (- (floor (- r))) (floor r)))
;; flo->dec : Real -> Decimal
(define (flo->dec fl) (or (parse-decimal (number->string (exact->inexact fl))) (integer->decimal 0)))

;; ---- extensions and types -------------------------------------------------------------------
;; get-extensions : Item -> Coll   the extensions of a primitive or a complex node
(define (get-extensions x)
  (cond [(primitive-type? x) (element-extension x)]
        [(fhir? x) (navigate (list x) 'extension)]
        [else '()]))
;; ext-url : Item -> String | #f
(define (ext-url ex) (cond [(fhir? ex) (let ([u (navigate (list ex) 'url)]) (and (pair? u) (item->system (car u))))]
                           [(hash? ex) (hash-ref ex 'url #f)] [else #f]))

;; make-typeinfo : Symbol Symbol -> typeinfo   what type() answers, inspected as .namespace / .name
(define (make-typeinfo ns nm) (typeinfo (symbol->string ns) (symbol->string nm)))

;; ---- living examples ------------------------------------------------------------------------
(module+ test
  (require rackunit (only-in fhir/model/node fhir)
           (only-in "environment.rkt" make-env)
           (only-in "parser/ast.rkt" fp-lit fp-lit-value fp-invoke)
           (only-in "decimal.rkt" parse-decimal decimal->string)
           (only-in "temporal-ops.rkt" moment->string)
           (only-in "value.rkt" fp-quantity-unit fp-quantity-value))
  ;; call : Symbol Coll Any ... -> Coll   an eager or lazy call whose arguments are literals
  (define (lit-ev ast focus env) (list (fp-lit-value ast)))
  (define (call name subject . args)
    (apply-function name subject (map fp-lit args) (make-env subject) lit-ev subject))
  ;; call/colls : Symbol Coll Coll ... -> Coll   arguments given as whole collections
  (define (coll-ev ast focus env) (fp-lit-value ast))
  (define (call/colls name subject . args)
    (apply-function name subject (map fp-lit args) (make-env subject) coll-ev subject))

  ;; dispatch: the catalogue, arity, and the error kinds
  (check-true (function-known? 'where))
  (check-false (function-known? 'nope))
  (check-exn #rx"unknown function" (lambda () (call 'nope '())))
  (check-exn #rx"arity" (lambda () (call 'startsWith '("a"))))
  (check-exn #rx"expected a singleton" (lambda () (call 'upper '("a" "b"))))

  ;; existence / subsetting
  (check-equal? (call 'empty '()) '(#t))
  (check-equal? (call 'count '(1 2 3)) '(3))
  (check-equal? (call 'first '(1 2)) '(1))
  (check-equal? (call 'last '()) '())
  (check-equal? (call 'tail '(1 2 3)) '(2 3))
  (check-equal? (call 'skip '(1 2 3) 1) '(2 3))
  (check-equal? (call 'skip '(1 2 3) 5) '())
  (check-equal? (call 'skip '(1 2 3) "x") '(1 2 3))      ; a non-integer count leaves the input
  (check-equal? (call 'take '(1 2 3) 2) '(1 2))
  (check-equal? (call 'distinct '(1 2 1)) '(1 2))
  (check-equal? (call 'isDistinct '(1 2 1)) '(#f))
  (check-equal? (call 'union '(1 2) 2) '(1 2))
  (check-equal? (call 'combine '(1 2) 2) '(1 2 2))
  (check-equal? (call 'allTrue '(#t #t)) '(#t))
  (check-exn #rx"Booleans" (lambda () (call 'anyTrue '(1))))

  ;; conversions: the Converters and their toX / convertsToX wrappers
  (check-equal? (->integer "12") 12)
  (check-equal? (->integer "1.5") 'no)
  (check-equal? (->boolean "yes") #t)
  (check-equal? (->boolean "0.0") #f)
  (check-equal? (->boolean 2) 'no)
  (check-equal? (decimal->string (->decimal "1.50")) "1.50")
  (check-equal? (fp-quantity-unit (->quantity "4 'mg'")) "mg")
  (check-equal? (fp-quantity-unit (->quantity "1 day")) "day")
  (check-equal? (->quantity "1 bogus") 'no)
  (check-equal? (moment->string (->date "2024-03")) "@2024-03")
  (check-equal? (moment->string (->date (->datetime "2024-03-05T10:00"))) "@2024-03-05")
  (check-equal? (moment->string (->time "T10:30")) "@T10:30")
  (check-equal? (call 'toInteger '("7")) '(7))
  (check-equal? (call 'toInteger '("x")) '())
  (check-equal? (call 'convertsToInteger '("x")) '(#f))
  ;; strings convert by N1's patterns: `'#x10'` read as Racket's hex was 16, `'1e3'` 1000
  (check-equal? (->integer "#x10") 'no)
  (check-equal? (->integer "+7") 7)
  (check-equal? (->decimal "1e3") 'no)
  (check-equal? (->decimal "#e1.5") 'no)
  (check-equal? (decimal->string (->decimal "-2.50")) "-2.50")
  (check-equal? (call 'convertsToDecimal '("1e3")) '(#f))
  (check-equal? (call 'toString '(#t)) '("true"))
  ;; a complex value has no string form: no answer, and convertsToString() says so (both raised)
  (let ([cc (fhir 'CodeableConcept (hasheq 'text "x"))])
    (check-equal? (call 'toString (list cc)) '())
    (check-equal? (call 'convertsToString (list cc)) '(#f))
    (check-equal? (call 'convertsToString '("a")) '(#t)))

  ;; strings
  (check-equal? (call 'upper '("ab")) '("AB"))
  (check-equal? (call 'length '()) '())
  (check-equal? (call 'startsWith '("abc") "ab") '(#t))
  (check-equal? (call 'indexOf '("abcab") "ca") '(2))
  (check-equal? (call 'indexOf '("abc") "z") '(-1))
  (check-equal? (call 'substring '("abcdef") 2 2) '("cd"))
  (check-equal? (call 'substring '("abc") 5) '())
  (check-equal? (call 'replace '("a.b.c") "." "-") '("a-b-c"))
  (check-equal? (call 'replaceMatches '("a1b22") "[0-9]+" "#") '("a#b#"))
  (check-equal? (call 'replaceMatches '("abc") "" "#") '("abc"))   ; an empty pattern is a no-op
  (check-equal? (call 'matchesFull '("abc") "ab") '(#f))
  (check-equal? (call 'matches '("abc") "ab") '(#t))
  ;; PCRE: a `]` outside a class is literal (FHIR's eld-20 failed on every ElementDefinition), a
  ;; substitution names groups as $1 / ${name} and `&` is itself; flags; a bad pattern is FHIRPath's error
  (check-equal? (call 'matches '("value[x]") "^[a-z]+(\\[x])?$") '(#t))
  (check-equal? (call 'replaceMatches '("a.b") "[.]" "&") '("a&b"))
  (check-equal? (call 'replaceMatches '("ab") "(?<x>b)" "<${x}$1>") '("a<bb>"))
  (check-equal? (call 'matches '("ABC") "b" "i") '(#t))
  (check-equal? (call 'replaceMatches '("aBc") "b" "-" "i") '("a-c"))
  (check-exn (lambda (x) (and (exn:fp? x) (regexp-match? #rx"invalid regular expression" (exn-message x))))
             (lambda () (call 'matches '("a") "(")))
  (check-equal? (call 'split '("a,b,,c") ",") '("a" "b" "" "c"))
  (check-equal? (call 'join '("a" "b") "-") '("a-b"))
  (check-equal? (call 'join '()) '())
  (check-equal? (call 'toChars '("ab")) '("a" "b"))
  (check-equal? (call 'escape '("<a&b>") "html") '("&lt;a&amp;b&gt;"))
  (for ([kind '("html" "json")] [x '("<'\"&>" "a\"\\\n")])
    (check-equal? (unescape-str (escape-str x kind) kind) x kind))
  (for ([kind '("base64" "urlbase64" "hex")])
    (check-equal? (decode-str (encode-str "hello, world?/+" kind) kind) "hello, world?/+" kind))
  (check-equal? (call 'encode '("hi") "hex") '("6869"))

  ;; math
  (check-equal? (map decimal->string (call 'abs (list (parse-decimal "-1.50")))) '("1.50"))
  (check-equal? (map decimal->string (call 'round (list (parse-decimal "2.345")) 2)) '("2.35"))
  (check-equal? (call 'truncate (list (parse-decimal "-2.7"))) '(-2))     ; an Integer, not a Decimal
  (check-equal? (call 'floor (list (parse-decimal "-2.1"))) '(-3))
  (check-equal? (call 'ceiling (list (parse-decimal "1.1"))) '(2))
  (check-equal? (call 'floor '(1)) '(1))
  (check-exn #rx"singleton" (lambda () (call 'floor '(1 2))))
  (check-exn #rx"precision must be 0 or more" (lambda () (call 'round (list (parse-decimal "1.5")) -1)))
  (check-equal? (map decimal->string (call 'sqrt '(16))) '("4.0"))     ; through floating point
  (check-equal? (call 'sqrt '(-1)) '())
  (check-equal? (map decimal->string (call 'log '(8) 2)) '("3.0"))
  (check-equal? (decimal->string (dec-boundary (parse-decimal "1.5") 2 #t)) "1.45")
  (check-equal? (decimal->string (dec-boundary (parse-decimal "1.5") 2 #f)) "1.55")
  (check-false (dec-boundary (parse-decimal "1") 29 #t))
  (check-equal? (map decimal->string (call 'lowBoundary (list (parse-decimal "1.5")) 2)) '("1.45"))

  ;; beyond N1: lastIndexOf, coalesce, toLong, the aggregates, the components, repeatAll, combine's order
  (check-equal? (call 'lastIndexOf '("abc abc") "a") '(4))
  (check-equal? (call 'lastIndexOf '("0123") "") '(4))
  (check-equal? (call 'lastIndexOf '("abc") "x") '(-1))
  (check-equal? (call/colls 'coalesce '(1) '() '("b") '("c")) '("b"))
  (check-equal? (call/colls 'coalesce '(1) '() '()) '())
  (check-equal? (call 'toLong '("123")) (list (fp-long 123)))
  (check-equal? (call 'toLong '("99999999999999999999")) '())
  (check-equal? (call 'convertsToLong '("abc")) '(#f))
  (check-equal? (call 'sum '(1 2 3)) '(6))
  (check-equal? (map decimal->string (call 'sum (list (parse-decimal "1.0") (parse-decimal "2.5")))) '("3.5"))
  (check-equal? (call 'min '(2 4 1)) '(1))
  (check-equal? (call 'max '("a" "c" "b")) '("c"))
  (check-equal? (call 'sum '()) '())
  (check-equal? (map decimal->string (call 'avg '(1 2))) '("1.5"))
  (check-exn #rx"one type" (lambda () (call 'sum (list 1 "a"))))
  (check-exn #rx"one type" (lambda () (call 'sum '(#t #f))))
  (check-equal? (call 'yearOf (list (->datetime "2014-01-05T10:30:00.000"))) '(2014))
  (check-equal? (call 'monthOf (list (->date "2012"))) '())
  (check-equal? (call 'hourOf (list (->datetime "2012-01-01T16:30:40.002-07:00"))) '(16))
  (check-equal? (call 'millisecondOf (list (->datetime "2012-01-01T12:30:00.002-07:00"))) '(2))
  (check-equal? (map decimal->string (call 'timezoneOffsetOf (list (->datetime "2012-01-01T12:30:00.000-07:00")))) '("-7.0"))
  (check-equal? (map decimal->string (call 'timezoneOffsetOf (list (->datetime "2012-01-01T12:30:00.000+08:45")))) '("8.75"))
  (check-equal? (map moment->string (call 'dateOf (list (->datetime "2012-01-01T12:30:00.000-07:00")))) '("@2012-01-01"))
  (check-equal? (map moment->string (call 'timeOf (list (->datetime "2012-01-01T12:30:00.000-07:00")))) '("@T12:30:00.000"))
  (check-equal? (call 'yearOf (list (->time "10:00"))) '())
  (check-equal? (call/colls 'combine '(1 1 2) '(2 3) '(#t)) '(1 1 2 2 3))
  (check-exn #rx"memberOf[(][)] is not implemented here: FHIR.s memberOf[(][)] needs a terminology service"
             (lambda () (call 'memberOf '("a") "http://x")))

  ;; sort, precision
  (check-equal? (call 'sort '(3 1 2)) '(1 2 3))
  (check-equal? (call 'sort '("b" "a")) '("a" "b"))
  (check-equal? (call 'precision (list (parse-decimal "1.250"))) '(3))
  (check-equal? (moment-precision-digits (->date "2024-03")) 6)
  (check-equal? (moment-precision-digits (->time "10:30:15.25")) 8)

  ;; boolean, iif (lazy: the literal evaluator stands in for fp-eval)
  (check-equal? (call 'not '(#f)) '(#t))
  (check-equal? (call 'iif '(1) #t "yes" "no") '("yes"))
  (check-equal? (call 'iif '(1) #f "yes") '())
  (check-exn #rx"singleton" (lambda () (call 'iif '(1 2) #t "yes")))

  ;; type specifiers
  (check-equal? (ast->type (fp-invoke #f 'Quantity)) 'Quantity)
  (check-equal? (ast->type (fp-invoke (fp-invoke #f 'System) 'Decimal)) 'System.Decimal)
  (check-exn #rx"type specifier" (lambda () (ast->type (fp-lit 1))))

  ;; the clock reads one zone: today() is now()'s date
  (check-equal? (moment->string (->date (now-moment))) (moment->string (today-moment))))
