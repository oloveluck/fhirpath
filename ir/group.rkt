#lang racket/base

;;; ir/group.rkt — several programs over one input, their common parts computed once (Program* ->
;;; Program*). Common-subexpression elimination across a GROUP of expressions (a resource's search
;;; branches, an element's constraints: eval.rkt's `fhirpath-procedures`), through the same cells as
;;; a loop's invariants (ir/hoist.rkt): a part two of them hold is kept from its first use in a run of
;;; the group, its error raised there, and never computed when no program that runs reaches it.
;;;
;;; A part is SHARED when it stands at the ROOT of its programs — not in a loop's body, a sort's key,
;;; an aggregate, nor an operand a lazy operation evaluates with a focus of its own choosing (and/or
;;; evaluate theirs where they stand) — so its registers are the group's input in every program; it
;;; computes something (a navigation, a call, a loop); its effects are at most reading data
;;; (fhir/ir/effects); it calls neither resolve() (it records what it does not find, for each
;;; evaluation) nor trace, defineVariable or a cell; it reads no external a program of the group may
;;; define as a variable, and no selector. Equal parts (equal?, the programs lowered for one type) are
;;; one: each occurrence of the largest such parts is (lazy-call fp.once 'gK X). The cells are made for
;;; each run of the group by its entry, in the scope every program starts from.

(require racket/match racket/list
         fhir/ir/ast (submod fhir/ir/effects unchecked)
         (only-in (submod fhir/ir/passes unchecked) map-children)
         (only-in (submod fhir/ir/address unchecked) address-program)
         "effects.rkt"
         (only-in "hoist.rkt" invariant?))

(provide share-programs)

;; share-programs : (listof Program) Symbol|#f -> (values (listof Program) (listof Symbol))
;; the programs with their shared parts kept, and the keys of the cells a run needs
(define (share-programs ps root)
  (define of (fhirpath-effects root))
  (define names (defined-in ps))
  (define (shareable? x)
    (and (worth? x) (root-pure? x names)
         (andmap (lambda (k) (eq? k 'data)) (fx-kinds (of x root-ctx)))))
  ;; how many times each shareable part stands at a root
  (define counts (make-hash))
  (for ([p (in-list ps)]) (each-at-root (expr-program-expr p) (lambda (x) (when (shareable? x) (hash-update! counts x add1 0)))))
  (define keys (make-hash))
  (define (key-of x) (hash-ref! keys x (lambda () (string->symbol (format "g~a" (hash-count keys))))))
  (define (share x)
    (match x
      [_ #:when (and (shareable? x) (>= (hash-ref counts x 0) 2))
         (ir-lazy-call 'fp.once (list (ir-lit (key-of x) 'Any #f) x) (expr-loc x))]
      [_ (map-at-root x share)]))
  (define shared
    (for/list ([p (in-list ps)])
      (match p [(expr-program pps t x) (address-program (expr-program pps t (share x)))])))
  (values shared (sort (hash-values keys) symbol<?)))

;; each-at-root : Expr (Expr -> Any) -> Void   `f` on every node that stands at the root
(define (each-at-root x f)
  (f x)
  (map-at-root x (lambda (c) (each-at-root c f) c))
  (void))

;; map-at-root : Expr (Expr -> Expr) -> Expr   the node with `f` applied to its children that stand
;; at the root (the others as they are)
(define (map-at-root x f)
  (map-children x (lambda (c role)
                    (if (at-root? x role) (f c) c))))
;; at-root? : Expr Role -> Boolean   is a child in this role evaluated with the node's own focus?
(define (at-root? x role)
  (match* (x role)
    [(_ (or 'body 'key 'init)) #f]
    [((ir-lazy-call op _ _) (list 'lazy i)) (or (zero? i) (memq op '(fp.op.and fp.op.or fp.cells fp.once)))]
    [((ir-lazy-call _ _ _) _) #f]
    [(_ _) #t]))

;; worth? : Expr -> Boolean   something to compute, more than one step of a register (a cell costs
;; what a step does)
(define (worth? x)
  (match x
    [(ir-nav (? ir-var?) _ _) #f]
    [_ (or (ir-nav? x) (ir-call? x) (ir-lazy-call? x) (ir-each? x) (ir-sort? x) (ir-aggregate? x) (ir-if? x))]))

;; root-pure? : Expr Names -> Boolean   as hoist.rkt's `invariant?`, but a register may be read: at
;; the root it is the input (a loop inside the part binds its own)
(define (root-pure? x names)
  (match x
    [(? ir-var?) #t]
    [(ir-nav s _ _) (root-pure? s names)]
    [(or (ir-call op os _) (ir-lazy-call op os _))
     (and (not (memq op '(fp.resolve fp.defineVariable fp.trace fp.cells fp.once))) (andmap (lambda (o) (root-pure? o names)) os))]
    [(ir-let '() b _) (root-pure? b names)]
    [(ir-if c a b _) (andmap (lambda (y) (root-pure? y names)) (list c a b))]
    [(ir-each _ s _ b _) (and (root-pure? s names) (root-pure? b names))]
    [(ir-sort s ks _) (and (root-pure? s names) (andmap (lambda (k) (root-pure? (car k) names)) ks))]
    [(ir-aggregate s _ b i _) (and (root-pure? s names) (root-pure? b names) (or (not i) (root-pure? i names)))]
    [_ (invariant? x names)]))   ; a literal, an external

;; defined-in : (listof Program) -> (listof String) | 'any   the names the programs define
(define (defined-in ps)
  (for/fold ([acc '()]) ([p (in-list ps)])
    (if (eq? acc 'any) 'any
        (let walk ([x (expr-program-expr p)] [acc acc])
          (define acc*
            (match x
              [(ir-lazy-call 'fp.defineVariable (list* _ (ir-lit (? string? n) _ _) _) _) (if (eq? acc 'any) 'any (cons n acc))]
              [(or (ir-lazy-call 'fp.defineVariable _ _) (ir-call 'fp.defineVariable _ _)) 'any]
              [_ acc]))
          (define cs '())
          (map-children x (lambda (c _r) (set! cs (cons c cs)) c))
          (for/fold ([a acc*]) ([c (in-list (reverse cs))]) (if (eq? a 'any) 'any (walk c a)))))))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in fhir/ir/print ir->sexp)
           (only-in "../parser/parse.rkt" parse-fhirpath) (only-in "lower.rkt" lower-program))
  (define (shared texts [type 'Observation])
    (define-values (ps keys) (share-programs (for/list ([t texts]) (lower-program (parse-fhirpath t) type)) type))
    (values (for/list ([p ps]) (match (ir->sexp p) [(list 'expr-program _ _ e) e])) keys))
  (define (count-once s) (cond [(pair? s) (+ (if (eq? (car s) 'fp.once) 1 0) (count-once (car s)) (count-once (cdr s)))] [else 0]))
  ;; a path two branches start with is kept once
  (define-values (ps keys) (shared '("value.ofType(Quantity)" "value.ofType(Quantity).value" "code")))
  (check-equal? (length keys) 1)
  (check-equal? (map count-once ps) '(1 1 0))
  ;; nothing in a loop's body, nothing that calls resolve()
  (define-values (ps2 keys2) (shared '("component.where(code.text = 'a')" "component.where(code.text = 'b')" "subject.resolve()" "subject.resolve().id")))
  (check-match ps2 (list `(each . ,_) `(each . ,_) _ _))
  (check-equal? (map count-once ps2) '(0 0 0 0))
  ;; one program alone: nothing is shared within it unless it repeats a part
  (define-values (ps3 keys3) (shared '("code.coding.code | code.coding.display")))
  (check-equal? keys3 '(g0)))
