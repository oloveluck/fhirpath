#lang racket/base

;;; ir/rewrite.rkt — the traversal FHIRPath's passes over the IR share: bottom-up, each node rewritten
;;; after its children, told where it stands.
;;;
;;; A Place is (place cx where):
;;;   cx    : Ctx      fhir/ir/effects' context (the program's root, a loop body's item, an operand a
;;;                    lazy function evaluates as it chooses)
;;;   where : Where    ir/types' (cons Focus This): the focus's type and $this's
;;; Both are computed from the ORIGINAL node a child belongs to ((submod fhir/ir/passes unchecked) `map-children` tells
;;; the role), by the rules ir/effects and ir/types state — so a pass asks the inference about the
;;; place a node stood in before any rewriting.

(require racket/match
         fhir/ir/ast (submod fhir/ir/effects unchecked)
         (only-in (submod fhir/ir/passes unchecked) map-children)
         (only-in (submod fhir/ir/address unchecked) address-program)
         (only-in "effects.rkt" lazy-ctx)
         (only-in "types.rkt" child-where))

(provide (struct-out place) root-place child-place rewrite with-body)

(struct place (cx where))

;; root-place : Symbol|#f -> Place   the program's own place, for a root of this type
(define (root-place root) (place root-ctx (cons root root)))

;; child-place : Expr Role Place -> Place
(define (child-place x role pl)
  (define cx (place-cx pl))
  (place (match* (x role)
           [(_ (or 'body 'key)) (item-ctx cx)]
           [(_ 'init) (ctx 'unknown (ctx-vars cx))]
           [((ir-lazy-call op _ _) (list 'lazy i)) (ctx (lazy-ctx op i (ctx-where cx)) (ctx-vars cx))]
           [(_ _) cx])
         (child-where x role (place-where pl))))

;; rewrite : Expr Place (Expr Place -> Expr) -> Expr   the children rewritten in their places, then
;; `f` on the node rebuilt from them
(define (rewrite x pl f)
  (f (map-children x (lambda (c role) (rewrite c (child-place x role pl) f))) pl))

;; with-body : Program Expr -> Program   the program with this body, addressed: the program itself
;; when the body is its own (a pass that changed nothing hands back its input, unaddressed again)
(define (with-body p body)
  (match p
    [(expr-program ps t x) (if (eq? body x) p (address-program (expr-program ps t body)))]))
