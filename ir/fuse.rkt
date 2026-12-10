#lang racket/base

;;; ir/fuse.rkt — loops fused with what consumes them, and stopped at their absorbing element (core ->
;;; core). Deforestation (Wadler 1990; Gill, Launchbury & Peyton Jones's short cut, 1993) for an
;;; ORDERED collection language, with the early exit of a fold that has met its absorbing element
;;; (the research survey's section 2) — legal only where the error rule allows it.
;;;
;;; The rules, in the order they are tried (each on a node whose children are already rewritten):
;;;   X.where(p).exists()   (exists() (filter X p))   ->  (exists X p)
;;;   X.where(p).empty()    (empty (filter X p))      ->  (not (exists X p))
;;;       No early exit in either: the fused loop tests every item, as the filter did, so whatever p
;;;       raises it raises at the same item; only the intermediate list is gone. Exact.
;;;   (exists X p)  ->  (any X p)              when p is PURE (no effect, cannot raise:
;;;                                             fhir/ir/effects, in the body's context): the loop
;;;                                             may stop at the first true, since the tests it skips
;;;                                             could neither raise nor be seen
;;;   X.where(p).first()    (first (filter X p))      ->  (find X p)   when p is pure
;;;   X.where(p)[0]         (index (filter X p) 0)    ->  (find X p)   when p is pure
;;; Nothing is reordered: the items are tested in their order, and X is evaluated whole first, as
;;; before. all() already stops at its first false (the reference does). tests/optimize-test.rkt
;;; checks each rule exhaustively over collections of up to three items whose tests are true, false,
;;; empty, a non-Boolean, several items or an error — and that dropping the purity guard is wrong.

(require racket/match
         fhir/ir/ast (submod fhir/ir/effects unchecked)
         (only-in (submod fhir/ir/address unchecked) address-program)
         "effects.rkt" "rewrite.rkt")

(provide fuse-program)

;; fuse-program : Program Symbol|#f -> Program
(define (fuse-program p root)
  (define of (fhirpath-effects root))
  (define (fuse x pl)
    (define cx (place-cx pl))
    (define (pure-body? b) (pure-fx? (of b (item-ctx cx))))
    (define (locs . xs) (fuse-locs (map expr-loc xs)))
    (match x
      [(ir-lazy-call 'fp.exists (list (and f (ir-each 'filter s n b _))) l)
       (fuse (ir-each 'exists s n b (locs x f)) pl)]
      [(ir-call 'fp.empty (list (and f (ir-each 'filter s n b _))) l)
       (ir-call 'fp.not (list (fuse (ir-each 'exists s n b (locs f)) pl)) l)]
      [(ir-each 'exists s n (? pure-body? b) l) (ir-each 'any s n b l)]
      [(ir-call 'fp.first (list (and f (ir-each 'filter s n (? pure-body? b) _))) l)
       (ir-each 'find s n b (locs x f))]
      [(ir-call 'fp.op.index (list (and f (ir-each 'filter s n (? pure-body? b) _)) (ir-lit 0 _ _)) l)
       (ir-each 'find s n b (locs x f))]
      [_ x]))
  (match p
    [(expr-program ps t x) (address-program (expr-program ps t (rewrite x (root-place root) fuse)))]))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in fhir/ir/print ir->sexp)
           (only-in "../parser/parse.rkt" parse-fhirpath) (only-in "lower.rkt" lower-program))
  (define (fused text [type 'Patient])
    (match (ir->sexp (fuse-program (lower-program (parse-fhirpath text) type) type)) [(list 'expr-program _ _ e) e]))
  ;; a pure test: the loop stops at the first item that holds
  (check-match (fused "name.where(use = 'official').exists()") `(each any (nav . ,_) $this (call fp.is-true . ,_)))
  (check-match (fused "name.where(use = 'official').empty()") `(call fp.not (each any . ,_)))
  (check-match (fused "name.where(use = 'official').first()") `(each find . ,_))
  (check-match (fused "name.where(use = 'official')[0]") `(each find . ,_))
  (check-match (fused "name.exists(use = 'official')") `(each any . ,_))
  ;; a test that may raise: fused, but every item still tested
  (check-match (fused "name.where(given.single() = 'x').exists()") `(each exists . ,_))
  (check-match (fused "name.where(given.single() = 'x').first()") `(call fp.first (each filter . ,_)))
  ;; untyped: the focus of a body is still one item
  (check-match (fused "name.where(use = 'official').exists()" #f) `(each any . ,_))
  ;; nothing else changes
  (check-match (fused "name.where(use = 'official').count()") `(call fp.count (each filter . ,_)))
  (check-match (fused "name.where(use = 'official')[1]") `(call fp.op.index . ,_)))
