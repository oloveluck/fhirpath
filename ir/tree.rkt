#lang racket/base

;;; ir/tree.rkt — `ir-tree`, the reference back end of FHIRPath's Core IR: a `match` per form at
;;; every evaluation, nothing decided ahead.
;;;
;;; It runs an expr-program lowered by ir/lower.rkt over FHIRPath's run-time state, as eval.rkt's
;;; walker does: an Expr is evaluated against a focus Coll and an Env (environment.rkt).
;;;   (var $focus)  the focus        (var $this) $this   (var $index) $index   (var $total) $total
;;;   (var x)       a name an ir-let bound (kept in the environment's scope, by name)
;;;   (ext n)       %n: a scope's variable, a caller's external, the well-known constants
;;;   (let bs b)    a scope of its own (env-clone-vars), its bindings defined in it in order
;;;   (nav s step)  the Input protocol's step (ir/input.rkt), over s's items
;;;   (call op …)   the operands in order, then the catalogue's implementation (ir/catalogue.rkt)
;;;   (lazy-call op …)  the implementation, handed the operands and this evaluator
;;;   (if c t e)    the catalogue's truth test (fp.is-true) on c
;;;   (each k s x b)   over s's items in order, each the focus and $this of b (its own scope,
;;;                 $index its position): map appends; filter keeps an item whose b is [true];
;;;                 all is true while every b is (stopping at the first that is not); exists is
;;;                 true when any b is (every item tested); repeat / repeat-all as functions.rkt's
;;;   (sort s keys) the items in their natural order, or by the keys (each with the item as focus)
;;;   (aggregate s $total b i)   functions.rkt's aggregate()
;;;   (new T fields)   an instance selector over the focus
;;; A truth is never read from a host boolean: it is the catalogue's fp.is-true.

(require racket/match racket/list
         fhir/ir/ast fhir/ir/catalogue fhir/ir/input
         (submod "../error.rkt" unchecked)
         (submod "../environment.rkt" unchecked)
         (only-in (submod "../functions.rkt" unchecked) proj-env repeat-proj repeat-all sys-cmp keys-cmp/dirs
                  fn-proc function-entry)
         (only-in "../runtime.rkt" lit->coll new-instance*)
         "literal.rkt" "input.rkt" "catalogue.rkt")

(provide tree-eval tree-supports?)

;; protocol : the Input protocol the back end reads data through
(define protocol fhir-node-protocol)

;; tree-eval : Expr Coll Env -> Coll
(define (tree-eval x coll e)
  (match x
    [(ir-lit v _ _) (lit->coll (fhirpath-literal v))]
    [(ir-var '$focus _ _) coll]
    [(ir-var '$this _ _) (env-this e)]
    [(ir-var '$index _ _) (list (env-index e))]
    [(ir-var '$total _ _) (env-total e)]
    [(ir-var name _ _)
     (or (hash-ref (unbox (env-vars e)) (symbol->string name) #f)
         (fp-error 'semantic (format "unknown variable ~a" name)))]
    [(ir-ext name _)
     (or (env-lookup-external e (symbol->string name))
         (fp-error 'semantic (format "unknown environment variable %~a" name)))]
    [(ir-let bindings body _)
     (define e* (env-clone-vars e))
     (for ([b (in-list bindings)])
       (env-define-var e* (symbol->string (car b)) (tree-eval (cadr b) coll e*)))
     (tree-eval body coll e*)]
    [(ir-nav source s _) (((input-protocol-step protocol) s) (tree-eval source coll e))]
    [(ir-call op operands _)
     (define colls (for/list ([o (in-list operands)]) (tree-eval o coll e)))
     (apply (operation op) e colls)]
    [(ir-lazy-call op operands _) ((operation op) operands coll e tree-eval)]
    [(ir-if c t f _) (if (true? e (tree-eval c coll e)) (tree-eval t coll e) (tree-eval f coll e))]
    [(ir-each kind source _ body _) (each kind (tree-eval source coll e) body e)]
    [(ir-sort source keys _)
     (define s (tree-eval source coll e))
     (if (null? keys)
         (sort s (lambda (x y) (< (sys-cmp x y) 0)))
         (let ([ks (for/list ([k (in-list keys)]) (cons (car k) (eq? (cdr k) 'desc)))])
           (sort s (lambda (x y) (< (keys-cmp/dirs ks x y e tree-eval) 0)))))]
    [(ir-aggregate source _ body init _)
     (define s (tree-eval source coll e))
     (define start (if init (tree-eval init s e) '()))
     (for/fold ([total start]) ([x (in-list s)] [i (in-naturals)])
       (tree-eval body (list x) (env-with-total (proj-env e x i) total)))]
    [(ir-new type fields _)
     (new-instance* type (for/list ([f (in-list fields)])
                           (cons (car f) (lambda (coll e) (tree-eval (cdr f) coll e))))
                    coll e)]
    [_ (fp-error 'semantic (format "ir-tree cannot run ~s" x))]))

;; operation : Symbol -> Procedure   the implementation of an id (the reference's own), else one
;; that says there is none when it runs
(define (operation op)
  (or (implementation 'ir-tree op)
      (lambda _ (fp-error 'semantic (format "no implementation of ~a" op)))))

;; true? : Env Coll -> Boolean   the catalogue's truth test: is the collection [true]?
(define (true? e c) ((operation 'fp.is-true) e c))

;; each : Kind Coll Expr Env -> Coll   the loop, item by item in order
(define (each kind s body e)
  (define (run x i) (tree-eval body (list x) (proj-env e x i)))
  (case kind
    [(map) (append* (for/list ([x (in-list s)] [i (in-naturals)]) (run x i)))]
    [(filter) (for/list ([x (in-list s)] [i (in-naturals)] #:when (true? e (run x i))) x)]
    [(all) (list (for/and ([x (in-list s)] [i (in-naturals)]) (true? e (run x i))))]
    [(exists) (list (pair? (for/list ([x (in-list s)] [i (in-naturals)] #:when (true? e (run x i))) x)))]
    [(repeat) (repeat-proj s body e tree-eval)]
    [(repeat-all) (repeat-all s body e tree-eval)]))

;; tree-supports? : Program -> Boolean   an expr-program of the forms above, its operations all
;; implemented, its loops binding $this and its folds $total
(define (tree-supports? p)
  (match p
    [(expr-program _ _ x) (supported? x)]
    [_ #f]))
(define (supported? x)
  (match x
    [(or (? ir-lit?) (? ir-var?) (? ir-ext?)) #t]
    [(ir-let bs body _) (and (andmap (lambda (b) (supported? (cadr b))) bs) (supported? body))]
    [(ir-nav s _ _) (supported? s)]
    [(or (ir-call op operands _) (ir-lazy-call op operands _))
     (and (implementation 'ir-tree op) (andmap supported? operands))]
    [(ir-if c t f _) (and (supported? c) (supported? t) (supported? f))]
    [(ir-each _ s '$this b _) (and (supported? s) (supported? b))]
    [(ir-sort s keys _) (and (supported? s) (andmap (lambda (k) (supported? (car k))) keys))]
    [(ir-aggregate s '$total b i _) (and (supported? s) (supported? b) (or (not i) (supported? i)))]
    [(ir-new _ fields _) (andmap (lambda (f) (supported? (cdr f))) fields)]
    [_ #f]))
