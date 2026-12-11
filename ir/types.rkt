#lang racket/base

;;; ir/types.rkt — the type of each node's items in a lowered program, read from the IR (the plan's
;;; "type annotation from the static pass", phase 2): the same rules ir/lower.rkt types by, so a pass
;;; may ask after the lowering what it knew while lowering.
;;;
;;; A Types is (Expr -> Symbol | #f): a node's items are nodes of that FHIR type or of a type built on
;;; it (#f: not known). Where each rule comes from (ir/lower.rkt):
;;;   (var $focus)        the focus's type: the root type at the root, the source's in a loop's body
;;;   (var $this)         $this's: the root type at the root, the source's in a loop's body
;;;   (nav s step)        a resolved step: what `step-for` answers for its name and the type it names;
;;;                       a dynamic step of s's type: what `step-for` answers there (the type itself,
;;;                       for a head naming it); else nothing known
;;;   ofType(T), as(T), x as T                 T, when it has a schema and names no System type too
;;;   first last tail single skip take distinct intersect exclude trace, t[i]   their subject's
;;;   filter, find, sort                        their source's
;;;   a let '() x                               x's
;;; A loop's body and a sort key: the focus and $this the source's type (repeat's: none known); an
;;; aggregate's body the same, its initial value the source as focus; and/or operands, an eager
;;; call's operands, a union's scopes: where the node stands; a lazy function's arguments: nothing
;;; known. tests/evaluator-harness.rkt's `check-step-types` holds every type this says to the items
;;; that reach the node.

(require racket/match
         fhir/ir/ast
         (only-in "lower.rkt" step-for same-type-functions specifier-type))

(provide program-types expr-type)

;; A Where is (cons Focus This): the focus's type and $this's (each a Symbol or #f)

;; same-type-ids : OpIds whose items are their subject's
(define same-type-ids
  (for/list ([n (in-list same-type-functions)]) (string->symbol (format "fp.~a" n))))

;; expr-type : Expr Where -> Symbol | #f
(define (expr-type x w)
  (define (sub y) (expr-type y w))
  (match x
    [(ir-var '$focus _ _) (car w)]
    [(ir-var '$this _ _) (cdr w)]
    [(ir-nav s step _)
     (match step
       [(step-field k _ T) (let-values ([(_st t) (step-for k T)]) t)]
       [(step-dyn n) (define S (sub s)) (and S (let-values ([(st t) (step-for n S)]) (and (step-dyn? st) t)))]
       [_ #f])]
    [(ir-call (or 'fp.ofType 'fp.as 'fp.op.as 'fp.ofType/fast 'fp.op.as/fast) (list _ (ir-lit t _ _)) _) (specifier-type t)]
    [(ir-call 'fp.op.index (list t _) _) (sub t)]
    [(or (ir-call op (cons s _) _) (ir-lazy-call op (cons s _) _)) (and (memq op same-type-ids) (sub s))]
    [(ir-each (or 'filter 'find) s _ _ _) (sub s)]
    [(ir-sort s _ _) (sub s)]
    [(ir-let '() b _) (sub b)]
    [_ #f]))

;; child-where : Expr Role Where -> Where   where a child stands (fhir/ir/passes' Roles)
(define (child-where x role w)
  (match* (x role)
    [((ir-each (or 'repeat 'repeat-all) _ _ _ _) 'body) (cons #f #f)]
    [((ir-each _ s _ _ _) 'body) (let ([S (expr-type s w)]) (cons S S))]
    [((ir-sort s _ _) 'key) (let ([S (expr-type s w)]) (cons S S))]
    [((ir-aggregate s _ _ _ _) 'body) (let ([S (expr-type s w)]) (cons S S))]
    [((ir-aggregate s _ _ _ _) 'init) (cons (expr-type s w) (cdr w))]
    [((ir-lazy-call (or 'fp.op.and 'fp.op.or 'fp.cells 'fp.once) _ _) _) w]
    [((ir-lazy-call _ _ _) (list 'lazy 0)) w]
    [((ir-lazy-call _ _ _) _) (cons #f #f)]
    [(_ _) w]))
(provide child-where)

;; program-types : Program Symbol|#f -> (Expr -> Symbol | #f)   every node's type where it stands, by
;; identity (a node met in two places that disagree: not known)
(define (program-types p root)
  (local-require (only-in (submod fhir/ir/passes unchecked) map-children))
  (define table (make-hasheq))
  (define (walk x w)
    (define t (expr-type x w))
    (hash-set! table x (if (and (hash-has-key? table x) (not (eq? (hash-ref table x) t))) #f t))
    (map-children x (lambda (c role) (walk c (child-where x role w)) c))
    (void))
  (match p [(expr-program _ _ x) (walk x (cons root root))] [_ (void)])
  (lambda (x) (hash-ref table x #f)))

(module+ test
  (require rackunit (only-in fhir/r4/schemas) (only-in "../parser/parse.rkt" parse-fhirpath)
           (only-in "lower.rkt" lower-program))
  (define (root-type text [type 'Patient])
    (define p (lower-program (parse-fhirpath text) type))
    ((program-types p type) (expr-program-expr p)))
  (check-equal? (root-type "name") 'HumanName)
  (check-equal? (root-type "Patient.name") 'HumanName)
  (check-equal? (root-type "Patient") 'Patient)
  (check-equal? (root-type "name.where(use = 'x').first()") 'HumanName)
  (check-equal? (root-type "name.select(family)") #f)
  (check-equal? (root-type "name.period") 'Period)
  (check-equal? (root-type "name.period" #f) #f)
  (check-equal? (root-type "contact.name.ofType(HumanName)") 'HumanName)
  (check-equal? (root-type "name.sort(family)") 'HumanName)
  ;; in a loop's body the focus is the source's items
  (define p (lower-program (parse-fhirpath "name.where(period.exists())") 'Patient))
  (define types (program-types p 'Patient))
  (match (expr-program-expr p)
    [(ir-each _ _ _ (ir-call _ (list (ir-lazy-call _ (list fam) _)) _) _) (check-equal? (types fam) 'Period)]))
