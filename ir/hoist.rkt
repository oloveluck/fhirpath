#lang racket/base

;;; ir/hoist.rkt — a loop's invariant computed once a run of the loop, at its FIRST USE (core -> core).
;;; Loop-invariant code motion (Aho, Sethi & Ullman's; the research survey's section 2) held to the
;;; error rule: a value computed before a loop would raise where the program does not (a loop over
;;; nothing never computes it) and in another place. So nothing moves: the invariant stays where it
;;; is written, and the first evaluation of it in a run of the loop keeps its value for the next.
;;;   (each K S N B)  ->  (lazy-call fp.cells 'hM … (lazy-call fp.cells 'hN (each K S N B')))
;;;   in B', each invariant X  ->  (lazy-call fp.once 'hN X), a key of its own for each
;;; fp.cells and fp.once are ir/catalogue.rkt's: a cell made for each run of the loop in the scope it
;;; runs in, and X's value kept in it the first time X answers. X's error is raised where it is raised
;;; now (its first evaluation, which happens where it happened), and X is never computed when the
;;; loop runs zero times, or when no item reaches it.
;;;
;;; X is INVARIANT when it answers the same at every evaluation in the loop: it reads no variable (no
;;; register: not the item, not $index or $total — so it reads nothing of the loop), no external a
;;; defineVariable may name (`%v` reads a variable the body may define for each item: an external is
;;; taken only when the program defines no variable of its name, and none when a name is computed),
;;; no selector (it reads its input), and its effects are at most reading data (fhir/ir/effects: no
;;; clock, terminology, trace or binds); nor resolve() (it records what it does not find, once a
;;; call). What it reads is the same each time (the data is not changed by an evaluation), so the
;;; node it reads records what it left out the first time, as before: the reads are the same.
;;; Only what costs something is kept: a navigation, a call or a loop (an external alone is a table
;;; look-up, as the cell is). A test (fp.is-true) is never kept (it is a Truth, the dialect's rule
;;; puts it where it is), nor what is kept already (the pass is idempotent).
;;; Every invariant of a body is found at its outermost loop (the body of an inner loop sees no
;;; register of an outer one), and the outermost maximal ones are kept.

(require racket/match racket/list
         fhir/ir/ast (submod fhir/ir/effects unchecked)
         (only-in (submod fhir/ir/address unchecked) address-program)
         "effects.rkt")

(provide hoist-program invariant?)

;; hoist-program : Program Symbol|#f -> Program
(define (hoist-program p root)
  (match p
    [(expr-program ps t x)
     (define of (fhirpath-effects root))
     (define names (defined-names x))
     (define counter 0)
     (define (next-key!) (begin0 (string->symbol (format "h~a" counter)) (set! counter (add1 counter))))
     (define (keep? y)
       (and (worth-keeping? y) (invariant? y names)
            (andmap (lambda (k) (eq? k 'data)) (fx-kinds (of y (item-ctx root-ctx))))))
     (address-program (expr-program ps t (hoist x keep? next-key!)))]))

;; hoist : Expr (Expr -> Boolean) (-> Symbol) -> Expr   every loop whose body holds an invariant made
;; to keep it; the loops inside a kept invariant and inside a body are left as they are (a body's
;; invariants are found at its outermost loop)
(define (hoist x keep? next-key!)
  (define (go y) (hoist y keep? next-key!))
  (match x
    [(ir-each k s n b l)
     ;; each invariant kept under a key of its own, a cell for each made around the loop (two kept
     ;; under one key would answer the first's value for the second)
     (define keys '())
     (define b* (kept b keep? (lambda () (define key (next-key!)) (set! keys (cons key keys)) key)))
     (define s* (go s))
     (if (null? keys)
         (ir-each k s* n b l)
         (for/fold ([y (ir-each k s* n b* l)]) ([key (in-list keys)])
           (ir-lazy-call 'fp.cells (list (key-lit key) y) l)))]
    [(ir-lazy-call (or 'fp.cells 'fp.once) _ _) x]
    [_ (map-expr x go)]))

;; kept : Expr (Expr -> Boolean) (-> Symbol) -> Expr   the body with its outermost invariants kept,
;; each under a key of its own (asked of `key!`, which records it)
(define (kept x keep? key!)
  (define (go y) (kept y keep? key!))
  (match x
    [(ir-lazy-call (or 'fp.cells 'fp.once) _ _) x]
    [(ir-call 'fp.is-true _ _) (map-expr x go)]
    [_ #:when (keep? x) (ir-lazy-call 'fp.once (list (key-lit (key!)) x) (expr-loc x))]
    [_ (map-expr x go)]))

;; key-lit : Symbol -> Expr
(define (key-lit k) (ir-lit k 'Any #f))

;; worth-keeping? : Expr -> Boolean   a navigation, a call or a loop: something to compute
(define (worth-keeping? x)
  (or (ir-nav? x) (ir-call? x) (ir-lazy-call? x) (ir-each? x) (ir-sort? x) (ir-aggregate? x) (ir-if? x)))

;; invariant? : Expr Names -> Boolean   reads no variable, no external a program's variable may
;; shadow (Names: the variable names the program defines, or 'any when one is computed), no
;; selector, and calls neither resolve() nor what defines or keeps
(define (invariant? x names)
  (define (inv? y) (invariant? y names))
  (match x
    [(? ir-var?) #f]
    [(ir-ext n _) (and (list? names) (not (member (symbol->string n) names)))]
    [(? ir-lit?) #t]
    [(ir-let bs b _) (and (andmap (lambda (bd) (inv? (cadr bd))) bs) (inv? b))]
    [(ir-nav s _ _) (inv? s)]
    [(or (ir-call op os _) (ir-lazy-call op os _))
     (and (not (memq op '(fp.resolve fp.defineVariable fp.trace fp.cells fp.once))) (andmap inv? os))]
    [(ir-if c a b _) (and (inv? c) (inv? a) (inv? b))]
    [(ir-each _ s _ b _) (and (inv? s) (inv? b))]
    [(ir-sort s ks _) (and (inv? s) (andmap (lambda (k) (inv? (car k))) ks))]
    [(ir-aggregate s _ b i _) (and (inv? s) (inv? b) (or (not i) (inv? i)))]
    [_ #f]))

;; defined-names : Expr -> (listof String) | 'any   the names defineVariable is given in the program
(define (defined-names x)
  (let walk ([x x] [acc '()])
    (cond
      [(eq? acc 'any) 'any]
      [else
       (define acc*
         (match x
           [(ir-lazy-call 'fp.defineVariable (list* _ (ir-lit (? string? n) _ _) _) _) (cons n acc)]
           [(or (ir-lazy-call 'fp.defineVariable _ _) (ir-call 'fp.defineVariable _ _)) 'any]
           [_ acc]))
       (for/fold ([acc acc*]) ([c (in-list (children x))]) (if (eq? acc 'any) 'any (walk c acc)))])))

;; children : Expr -> (listof Expr)
(define (children x)
  (define cs '())
  (map-expr x (lambda (c) (set! cs (cons c cs)) c))
  (reverse cs))

;; map-expr : Expr (Expr -> Expr) -> Expr   the node rebuilt with `f` applied to each direct child
(define (map-expr x f)
  (map-children x (lambda (c _role) (f c))))

(require (only-in (submod fhir/ir/passes unchecked) map-children))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in fhir/ir/print ir->sexp)
           (only-in "../parser/parse.rkt" parse-fhirpath) (only-in "lower.rkt" lower-program))
  (define (hoisted text [type 'Bundle])
    (match (ir->sexp (hoist-program (lower-program (parse-fhirpath text) type) type)) [(list 'expr-program _ _ e) e]))
  (define (count-once s) (cond [(pair? s) (+ (if (eq? (car s) 'fp.once) 1 0) (count-once (car s)) (count-once (cdr s)))] [else 0]))
  ;; bdl-3's external comparison is kept once a run of the loop
  (define bdl3 (hoisted "entry.all(request.exists() = (((%resource.type = 'batch') or (%resource.type = 'transaction')) or (%resource.type = 'history')))"))
  (check-match bdl3 `(lazy-call fp.cells (lit 'h0) (each all . ,_)))
  (check-equal? (count-once bdl3) 1)
  ;; what reads the item stays
  (check-match (hoisted "entry.where(fullUrl = 'x')") `(each filter . ,_))
  ;; an external alone is not worth a cell
  (check-match (hoisted "entry.where(fullUrl = %resource.id)") `(lazy-call fp.cells . ,_))
  (check-match (hoisted "entry.where(fullUrl = %x)") `(each filter . ,_))
  ;; a variable the program defines is read by %name: never kept
  (check-match (hoisted "entry.select(defineVariable('x', fullUrl).select(%x.length()))") `(each map . ,_))
  ;; the clock and the trace are not kept
  (check-match (hoisted "entry.where(now() > @2000-01-01)") `(each filter . ,_))
  ;; two invariants of one loop: a cell each (with one key the second answered the first's value:
  ;; a generated expression found it)
  (define two (hoisted "entry.where((({} | {}) or ((@2019-02-29 != {}) implies fullUrl)))"))
  (check-match two `(lazy-call fp.cells (lit 'h0) (lazy-call fp.cells (lit 'h1) (each filter . ,_))))
  (check-equal? (count-once two) 2)
  ;; idempotent
  (define p (hoist-program (lower-program (parse-fhirpath "entry.all(%resource.type = 'batch')") 'Bundle) 'Bundle))
  (check-equal? (hoist-program p 'Bundle) p))
