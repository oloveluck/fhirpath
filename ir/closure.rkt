#lang racket/base

;;; ir/closure.rkt — `ir-closure`, FHIRPath's Core IR compiled to closures.
;;;
;;; The same recursion as ir-tree (ir/tree.rkt), each clause doing everything that depends only on
;;; the program BEFORE it returns its closure (a staged interpreter: the operation's implementation
;;; and the shape of its call, a literal's value, a variable's register, a step's navigation
;;; procedure, the truth test), the closure doing only what depends on the data. A later back end
;;; that emits code instead of closures is this function with each closure written as syntax.
;;; A Compiled is (Coll Env -> Coll); one is kept per IR node (an ephemeron table, emptied when the
;;; type registry moves: a step's plan rests on it).
;;; The rules that keep it equal to ir-tree, as eval.rkt's closure compiler keeps to its walker:
;;; compiling never raises (what would raise does so when its closure runs: an unreached branch
;;; raises nothing), and nothing that reads the input, the environment or the clock is computed
;;; ahead. A variable is found by its register, chosen when compiling (FHIRPath's four: the focus,
;;; $this, $index, $total), never looked up by name; a program that binds another name (an ir-let
;;; with bindings) is not supported here and runs on ir-tree.

(require racket/match racket/list
         fhir/ir/ast fhir/ir/input
         (only-in fhir/ir/backend operation-for)
         (only-in fhir/model/registry type-registry-generation)
         (submod "../error.rkt" unchecked)
         (submod "../environment.rkt" unchecked)
         (only-in (submod "../functions.rkt" unchecked) proj-env repeat-proj repeat-all sys-cmp keys-cmp/dirs)
         (only-in "../runtime.rkt" lit->coll new-instance*)
         "literal.rkt" "input.rkt" (only-in "tree.rkt" supports-on?))

(provide closure-compile closure-supports?)

(define protocol fhir-node-protocol)

;; compiled-nodes : (ephemeron hasheq Expr -> Compiled), for the registry generation it was made in
(define compiled-nodes (make-ephemeron-hasheq))
(define compiled-generation -1)

;; closure-compile : Expr -> Compiled   memoised per node
(define (closure-compile x)
  (define now (type-registry-generation))
  (unless (eqv? compiled-generation now)
    (hash-clear! compiled-nodes)
    (set! compiled-generation now))
  (or (hash-ref compiled-nodes x #f)
      (let ([c (compile-node x)])
        (hash-set! compiled-nodes x c)
        c)))

;; operation : Symbol -> Procedure   the implementation (else the reference's: a per-operation
;; fallback), or one that raises when it runs
(define (operation op)
  (or (operation-for 'ir-closure op)
      (lambda _ (fp-error 'semantic (format "no implementation of ~a" op)))))

;; ev : Compiled Coll Env -> Coll   the Evaluator a lazy operation is handed: a closure runs itself
(define (ev c coll e) (c coll e))

;; compile-node : Expr -> Compiled
(define (compile-node x)
  (match x
    [(ir-lit v _ _)
     (define lit (fhirpath-literal v))
     ;; a literal that is an error (@1940-02-30) raises when it runs, each time
     (define value (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll lit)))
     (if value (lambda (coll e) value) (lambda (coll e) (lit->coll lit)))]
    [(ir-var '$focus _ _) (lambda (coll e) coll)]
    [(ir-var '$this _ _) (lambda (coll e) (env-this e))]
    [(ir-var '$index _ _) (lambda (coll e) (list (env-index e)))]
    [(ir-var '$total _ _) (lambda (coll e) (env-total e))]
    [(ir-var name _ _) (lambda (coll e) (fp-error 'semantic (format "ir-closure keeps no variable ~a" name)))]
    [(ir-ext name _)
     (define text (symbol->string name))
     (lambda (coll e)
       (or (env-lookup-external e text) (fp-error 'semantic (format "unknown environment variable %~a" name))))]
    [(ir-let '() body _)
     (define cb (closure-compile body))
     (lambda (coll e) (cb coll (env-clone-vars e)))]
    [(ir-let _ _ _) (lambda (coll e) (fp-error 'semantic "ir-closure does not bind names: run this on ir-tree"))]
    [(ir-nav source s _)
     (define nav ((input-protocol-step protocol) s))
     (match source
       [(ir-var '$focus _ _) (lambda (coll e) (nav coll))]     ; a step of the focus: no source closure
       [_ (define cs (closure-compile source))
          (lambda (coll e) (nav (cs coll e)))])]
    [(ir-call op operands _) (compile-call (operation op) (map closure-compile operands))]
    [(ir-lazy-call op operands _)
     (define impl (operation op))
     (define cs (map closure-compile operands))
     (lambda (coll e) (impl cs coll e ev))]
    [(ir-if c t f _)                                          ; c is a Truth (the truth rule)
     (define cc (closure-compile c)) (define ct (closure-compile t)) (define cf (closure-compile f))
     (lambda (coll e) (if (cc coll e) (ct coll e) (cf coll e)))]
    [(ir-each kind source _ body _) (compile-each kind (closure-compile source) (closure-compile body))]
    [(ir-sort source keys _)
     (define cs (closure-compile source))
     (cond [(null? keys) (lambda (coll e) (sort (cs coll e) (lambda (x y) (< (sys-cmp x y) 0))))]
           [else
            (define ks (for/list ([k (in-list keys)]) (cons (closure-compile (car k)) (eq? (cdr k) 'desc))))
            (lambda (coll e) (sort (cs coll e) (lambda (x y) (< (keys-cmp/dirs ks x y e ev) 0))))])]
    [(ir-aggregate source _ body init _)
     (define cs (closure-compile source))
     (define cb (closure-compile body))
     (define ci (and init (closure-compile init)))
     (lambda (coll e)
       (define s (cs coll e))
       (define start (if ci (ci s e) '()))
       (for/fold ([total start]) ([x (in-list s)] [i (in-naturals)])
         (cb (list x) (env-with-total (proj-env e x i) total))))]
    [(ir-new type fields _)
     (define cfs (for/list ([f (in-list fields)]) (cons (car f) (closure-compile (cdr f)))))
     (lambda (coll e) (new-instance* type cfs coll e))]
    [_ (lambda (coll e) (fp-error 'semantic (format "ir-closure cannot run ~s" x)))]))

;; compile-call : Procedure (listof Compiled) -> Compiled   the operands in order, then the
;; implementation, the call's shape fixed by its number of operands
(define (compile-call impl cs)
  (match cs
    ['() (lambda (coll e) (impl e))]
    [(list c0) (lambda (coll e) (impl e (c0 coll e)))]
    [(list c0 c1) (lambda (coll e) (let* ([a (c0 coll e)] [b (c1 coll e)]) (impl e a b)))]
    [(list c0 c1 c2) (lambda (coll e) (let* ([a (c0 coll e)] [b (c1 coll e)] [c (c2 coll e)]) (impl e a b c)))]
    [_ (lambda (coll e) (apply impl e (for/list ([c (in-list cs)]) (c coll e))))]))

;; compile-each : Kind Compiled Compiled -> Compiled   ir-tree's loops; a test kind's body is a
;; Truth (a call of the truth op: the verifier holds every program to that)
(define (compile-each kind cs cb)
  (case kind
    [(map) (lambda (coll e)
             (define s (cs coll e))
             (append* (for/list ([x (in-list s)] [i (in-naturals)]) (cb (list x) (proj-env e x i)))))]
    [(filter) (lambda (coll e)
                (define s (cs coll e))
                (for/list ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) x))]
    [(all) (lambda (coll e)
             (define s (cs coll e))
             (list (for/and ([x (in-list s)] [i (in-naturals)]) (cb (list x) (proj-env e x i)))))]
    [(exists) (lambda (coll e)
                (define s (cs coll e))
                (list (pair? (for/list ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) x))))]
    [(any) (lambda (coll e)
             (define s (cs coll e))
             (list (for/or ([x (in-list s)] [i (in-naturals)]) (cb (list x) (proj-env e x i)))))]
    [(find) (lambda (coll e)
              (define s (cs coll e))
              (or (for/first ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) (list x)) '()))]
    [(repeat) (lambda (coll e) (repeat-proj (cs coll e) cb e ev))]
    [(repeat-all) (lambda (coll e) (repeat-all (cs coll e) cb e ev))]
    [else (lambda (coll e) (fp-error 'semantic (format "no loop of kind ~a" kind)))]))

;; closure-supports? : Program -> Boolean   what ir-tree supports (every operation implemented here,
;; or by the reference: operation-for), without a let that binds names
(define (closure-supports? p)
  (and (supports-on? 'ir-closure p)
       (let no-bindings? ([x (expr-program-expr p)])
         (match x
           [(ir-let bs body _) (and (null? bs) (no-bindings? body))]
           [(ir-nav s _ _) (no-bindings? s)]
           [(or (ir-call _ os _) (ir-lazy-call _ os _)) (andmap no-bindings? os)]
           [(ir-if c t f _) (and (no-bindings? c) (no-bindings? t) (no-bindings? f))]
           [(ir-each _ s _ b _) (and (no-bindings? s) (no-bindings? b))]
           [(ir-sort s ks _) (and (no-bindings? s) (andmap (lambda (k) (no-bindings? (car k))) ks))]
           [(ir-aggregate s _ b i _) (and (no-bindings? s) (no-bindings? b) (or (not i) (no-bindings? i)))]
           [(ir-new _ fs _) (andmap (lambda (f) (no-bindings? (cdr f))) fs)]
           [_ #t]))))
