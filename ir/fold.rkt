#lang racket/base

;;; ir/fold.rkt — two passes over FHIRPath's IR (core -> core): constant folding and scope removal.
;;;
;;; FOLD (constant folding and propagation, as every compiler since Kildall 1973 does it; here held
;;; to the error rule). A node is computed now, when the program is made, and replaced by the
;;; literal of its value when:
;;;   - it is CLOSED: no variable and no external anywhere in it (what it answers depends on nothing
;;;     the program is given);
;;;   - it has no effect beyond raising (fhir/ir/effects: no clock, data, terminology, trace, binds);
;;;   - computing it now (by ir-tree, the reference back end) raises nothing — a node that raises is
;;;     NOT folded: it raises when the program runs, in its place, as before (`@2019-02-29`, `1 / 'a'`);
;;;   - its value is no item or one item a literal can state, and that literal reads back as the very
;;;     value (`lit->coll`, compared with equal?): a decimal keeps its scale, a quantity its unit.
;;; A closed node with none of those effects computes the same value at every evaluation (the
;;; catalogue's implementations are functions of their operands), so the literal is that value.
;;; Besides, where only one operand is a literal (a Boolean rewrite, held exhaustively by
;;; tests/optimize-test.rkt over empty, true, false, a non-Boolean, several and an error):
;;;   false and B  ->  false            (and never reads B when its first operand is false)
;;;   true or B    ->  true
;;;   A and false  ->  false            when A is pure, holds at most one item and READS NOTHING
;;;   A or true    ->  true             likewise
;;; READS. Evaluating a navigation reads a lazy node's fields, and a node records what its reading left
;;; out (fhir/model/node `fhir-drops`): sql-on-fhir's notes on unread values ask the nodes a view read.
;;; So a rule that skips a subexpression which would have run skips it only where the subexpression
;;; reads nothing — a variable, an external, or a closed node (`reads-nothing?`); found when
;;; sql-on-fhir's guide test, run with the passes on, lost the note it quotes (2026-12-10).
;;;   if <closed test> then a else b  ->  a or b   (the test computed now, as above)
;;;
;;; EMPTIES (fold, run again after it with two rules more; measured on their own, the ceiling's
;;; multi-base expression, EXPERIMENTS.md). What the types pass makes `{}` reaches further:
;;;   (each K {} …)  ->  {} (map filter repeat repeat-all find), false (exists any), true (all):
;;;                      the body never runs, so nothing it would raise or read is skipped
;;;   {} | X, X | {}  ->  X when X holds at most one item (fhir/ir/effects), else distinct(X): union
;;;                      is distinct= of its operands appended (operators.rkt), distinct() is
;;;                      distinct= of one (functions.rkt), and `{}` reads and raises nothing
;;;
;;; SCOPES (administrative-let removal). The lowering puts each eager argument and each union
;;; operand in a scope of its own, `(let () x)`, so a defineVariable inside it is not seen outside;
;;; each scope costs a fresh variable table at every evaluation. Where x binds nothing (no `binds`
;;; effect anywhere in it) the scope is unobservable and is removed.
;;; Both passes re-address the program after (a scope was a frame: ir/address).

(require racket/match racket/list
         fhir/ir/ast (submod fhir/ir/effects unchecked)
         (only-in (submod fhir/ir/address unchecked) address-program)
         (only-in "../decimal.rkt" fp-decimal? decimal->string)
         (only-in "../value.rkt" fp-quantity? fp-quantity-value fp-quantity-unit fp-long? fp-long-v)
         (only-in "../temporal-ops.rkt" value->moment moment->string)
         (only-in (submod "../temporal-ops.rkt" unchecked) moment-kind)
         (only-in "../runtime.rkt" lit->coll)
         (only-in "../environment.rkt" make-env)
         "literal.rkt" "effects.rkt" "rewrite.rkt"
         (only-in "lower.rkt" literal-type)
         (only-in "tree.rkt" tree-eval))

(provide fold-program empties-program scopes-program value->literal closed? reads-nothing?)

;; ---- what a node's value is, as a literal ----------------------------------------------------------
;; value->literal : Item -> Literal | #f   a literal whose value is exactly this item (checked by reading
;; it back), else #f
(define (value->literal v)
  (define l
    (cond [(or (exact-integer? v) (string? v) (boolean? v)) v]
          [(fp-decimal? v) (lit-decimal (decimal->string v))]
          [(fp-long? v) (lit-long (number->string (fp-long-v v)))]
          [(fp-quantity? v)
           (define n (decimal->string (fp-quantity-value v)))
           (lit-quantity (if (regexp-match? #rx"^-?[0-9]+$" n) (string->number n) (lit-decimal n)) (fp-quantity-unit v))]
          [(value->moment v)
           => (lambda (m)
                (define text (substring (moment->string m) (if (eq? (moment-kind m) 'time) 2 1)))
                (case (moment-kind m) [(date) (lit-date text)] [(dateTime datetime) (lit-datetime text)] [(time) (lit-time text)] [else #f]))]
          [else #f]))
  (and l (literal? l)
       (equal? (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll (fhirpath-literal l))) (list v))
       l))

;; coll->literal : Coll -> Literal | #f
(define (coll->literal c)
  (cond [(null? c) 'empty]
        [(null? (cdr c)) (value->literal (car c))]
        [else #f]))

;; closed? : Expr -> Boolean   no variable, no external and no selector anywhere in it (what it
;; answers depends on nothing the program is given)
(define (closed? x)
  (match x
    [(or (? ir-var?) (? ir-ext?)) #f]
    [(ir-let bs b _) (and (andmap (lambda (b) (closed? (cadr b))) bs) (closed? b))]
    [(ir-nav s _ _) (closed? s)]
    [(or (ir-call _ os _) (ir-lazy-call _ os _)) (andmap closed? os)]
    [(ir-if c a b _) (and (closed? c) (closed? a) (closed? b))]
    [(ir-each _ s _ b _) (and (closed? s) (closed? b))]
    [(ir-sort s ks _) (and (closed? s) (andmap (lambda (k) (closed? (car k))) ks))]
    [(ir-aggregate s _ b i _) (and (closed? s) (closed? b) (or (not i) (closed? i)))]
    ;; a selector reads its input as well as its fields: of an empty input it answers nothing, of
    ;; several it raises (FHIRPath 3.0.0), so it is never closed. Folded as if closed, every
    ;; `Coding { code: 'c' }` became {} (found when the IR evaluator became the default:
    ;; tests/fhirpath3-test.rkt; the material and the generator held no selector).
    [(? ir-new?) #f]
    [_ #t]))

;; reads-nothing? : Expr -> Boolean   evaluating it reads no node's field: a variable, an external, or
;; a closed node (a literal, or what is made from literals alone)
(define (reads-nothing? x) (or (ir-var? x) (ir-ext? x) (closed? x)))

;; computed : Expr -> Coll | Boolean | #f   the node's value now (a Truth for a test), or #f when
;; computing it raises
(define (computed x)
  (with-handlers ([exn:fail? (lambda (_) 'raised)])
    (tree-eval x '() (make-env '()))))

;; lit : Literal Loc -> Expr
(define (lit v loc) (ir-lit v (literal-type v) loc))
(define (lit-is? x v) (match x [(ir-lit (== v) _ _) #t] [_ #f]))
;; empty-lit? : Expr -> Boolean   `{}`, or a scope holding only it
(define (empty-lit? x) (match x [(ir-lit 'empty _ _) #t] [(ir-let '() b _) (empty-lit? b)] [_ #f]))

;; ---- fold ---------------------------------------------------------------------------------------
;; fold-program : Program Symbol|#f [#:empties? Boolean] -> Program   with #:empties? the rules for
;; a loop over nothing and a union with nothing too (the pass `empties`: fold again, with them)
(define (fold-program p root #:empties? [empties? #f])
  (define of (fhirpath-effects root))
  (define (fold x pl)
    (define cx (place-cx pl))
    (define (pure-one? y) (let ([f (of y cx)]) (and (pure-fx? f) (at-most-one? (fx-card f)) (reads-nothing? y))))
    (define (distinct-of y l) (if (at-most-one? (fx-card (of y cx))) y (ir-call 'fp.distinct (list y) l)))
    (match x
      [(? ir-lit?) x]
      [(ir-if (? closed? c) a b _)
       (match (computed c) [#t a] [#f b] [_ x])]
      [(ir-lazy-call 'fp.op.and (list (? (lambda (a) (lit-is? a #f))) _) l) (lit #f l)]
      [(ir-lazy-call 'fp.op.or (list (? (lambda (a) (lit-is? a #t))) _) l) (lit #t l)]
      [(ir-lazy-call 'fp.op.and (list (? pure-one?) (? (lambda (b) (lit-is? b #f)))) l) (lit #f l)]
      [(ir-lazy-call 'fp.op.or (list (? pure-one?) (? (lambda (b) (lit-is? b #t)))) l) (lit #t l)]
      ;; a loop over nothing: its body never runs (it answers its kind's value of no items)
      [(ir-each (or 'map 'filter 'repeat 'repeat-all 'find) (? empty-lit?) _ _ l) #:when empties? (lit 'empty l)]
      [(ir-each (or 'exists 'any) (? empty-lit?) _ _ l) #:when empties? (lit #f l)]
      [(ir-each 'all (? empty-lit?) _ _ l) #:when empties? (lit #t l)]
      ;; a union with nothing: the other operand's distinct items (union is distinct= of the two
      ;; appended, operators.rkt; distinct() is distinct= of one), the operand itself when it holds at
      ;; most one item
      [(ir-call 'fp.op.union (list (? empty-lit?) y) l) #:when empties? (distinct-of y l)]
      [(ir-call 'fp.op.union (list y (? empty-lit?)) l) #:when empties? (distinct-of y l)]
      [(? truth?) x]                                 ; a test is a Truth, not a value: never a literal
      [(? closed?)
       #:when (null? (fx-kinds (of x cx)))
       (define v (computed x))
       (define l (and (list? v) (coll->literal v)))
       (if l (lit l (expr-loc x)) x)]
      [_ x]))
  (match p
    [(expr-program ps t x) (address-program (expr-program ps t (rewrite x (root-place root) fold)))]))

;; empties-program : Program Symbol|#f -> Program
(define (empties-program p root) (fold-program p root #:empties? #t))

;; truth? : Expr -> Boolean   a call of FHIRPath's truth operation
(define (truth? x) (and (ir-call? x) (eq? (ir-call-op x) 'fp.is-true)))

;; ---- scopes -------------------------------------------------------------------------------------
;; scopes-program : Program Symbol|#f -> Program
(define (scopes-program p root)
  (define of (fhirpath-effects root))
  (define (unscope x pl)
    (match x
      [(ir-let '() b _) #:when (not (memq 'binds (fx-kinds (of b (place-cx pl))))) b]
      [_ x]))
  (match p
    [(expr-program ps t x) (address-program (expr-program ps t (rewrite x (root-place root) unscope)))]))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in fhir/ir/print ir->sexp)
           (only-in "../parser/parse.rkt" parse-fhirpath) (only-in "lower.rkt" lower-program))
  (define (folded text [type 'Patient])
    (match (ir->sexp (empties-program (lower-program (parse-fhirpath text) type) type)) [(list 'expr-program _ _ e) e]))
  (define (unscoped text [type 'Patient])
    (match (ir->sexp (scopes-program (lower-program (parse-fhirpath text) type) type)) [(list 'expr-program _ _ e) e]))
  ;; closed arithmetic and comparisons become their value
  (check-equal? (folded "(1 + 2) * 3 = 9") '(lit #t (system Boolean)))
  (check-equal? (folded "1.50 + 1") '(lit (decimal "2.50") (system Decimal)))
  (check-equal? (folded "'a' & 'b'") '(lit "ab" (system String)))
  (check-equal? (folded "{}.first()") '(lit 'empty))
  (check-equal? (folded "4 'mg' + 1 'mg'") '(lit (quantity 5 "mg") (system Quantity)))
  (check-equal? (folded "@2014-01-25 + 1 day") '(lit (date "2014-01-26") (system Date)))
  (check-equal? (folded "@2014-01-25T10:00:00Z + 1 hour") '(lit (datetime "2014-01-25T11:00:00Z") (system DateTime)))
  ;; what raises is left to raise when it runs
  (check-match (folded "1 + 'a'") `(call fp.op.+ . ,_))
  (check-match (folded "@2019-02-29") `(lit (date "2019-02-29") . ,_))
  (check-match (folded "(1 | 2).single()") `(call fp.single . ,_))
  ;; what reads the clock, the data or the focus is left alone
  (check-match (folded "now() > @2000-01-01") `(call fp.op.> . ,_))
  (check-match (folded "'a'.trace('t')") `(lazy-call fp.trace . ,_))          ; a trace is seen when it runs
  (check-match (folded "today()") `(call fp.today . ,_))
  ;; a division's value is a decimal of eight places, stated exactly
  (check-equal? (folded "1 / 3") '(lit (decimal "0.33333333") (system Decimal)))
  (check-match (folded "active = true") `(call fp.op.= . ,_))
  ;; several items are no literal
  (check-match (folded "1 | 2") `(call fp.op.union . ,_))
  ;; the Boolean rewrites
  (check-equal? (folded "false and active") '(lit #f (system Boolean)))
  (check-equal? (folded "true or active") '(lit #t (system Boolean)))
  (check-match (folded "active and false") `(lazy-call fp.op.and . ,_))         ; `active` reads the resource
  (check-equal? (folded "name.where($this and false)") (folded "name.where(false)"))
  (check-match (folded "name.given and false") `(lazy-call fp.op.and . ,_))     ; several items may raise
  (check-match (folded "active and true") `(lazy-call fp.op.and . ,_))
  ;; a loop over nothing; a union with nothing
  (check-equal? (folded "{}.where(active)") '(lit 'empty))
  (check-equal? (folded "{}.exists(active)") '(lit #f (system Boolean)))
  (check-equal? (folded "{}.all(active)") '(lit #t (system Boolean)))
  (check-match (folded "{} | name") `(call fp.distinct . ,_))
  (check-match (folded "{} | active") `(let () (nav . ,_)))          ; one item: itself (scopes takes the let)
  (check-match (folded "name.given | {}") `(call fp.distinct . ,_))
  ;; scopes: removed where nothing is defined in them, kept where something is
  (check-equal? (unscoped "substring(1, 2)") '(call fp.substring (var $focus 0 0) (lit 1 (system Integer)) (lit 2 (system Integer))))
  (check-match (unscoped "select(defineVariable('v', 1)).first()") `(call fp.first . ,_))
  (check-match (unscoped "name | (1).defineVariable('v')") `(call fp.op.union ,_ (let () . ,_)))
  ;; a value read back as itself, or no literal
  (check-equal? (value->literal 3) 3)
  (check-false (value->literal (list 1)))
  (check-true (closed? (ir-call 'fp.op.+ (list (ir-lit 1 'Any #f) (ir-lit 2 'Any #f)) #f)))
  (check-false (closed? (ir-nav (ir-var '$focus #f #f) (step-dyn 'a) #f))))
