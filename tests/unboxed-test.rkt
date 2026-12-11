#lang racket/base

;;; unboxed-test.rkt — the forms ir/closure.rkt's unboxed mode answers itself, each held to the
;;; catalogue's implementation (docs/ir-optimization-plan.md: a specialized operation is its base,
;;; done another way).
;;;
;;; An R is a Coll, or one item standing for the collection of it. Each form (empty, count, not,
;;; exists() of no criterion, the truth test, = and !=, and/or, the type operations of a known
;;; type) is given every value of a pool in every form it can take — the list, and for a value of
;;; one item the item alone — and must answer what the implementation answers for the lists: the
;;; same items, or the same error (message and kind). and/or must also evaluate their right operand
;;; exactly when the implementation does.
;;; The pool: tests/traits-test.rkt's items (every kind of FHIR node and System value the material
;;; yields, a few of each, and the edge literals), alone, in pairs and in threes, and nothing.

(require rackunit racket/list racket/match
         (only-in fhir/r4/schemas)
         fhir/ir/ast
         (only-in "../environment.rkt" make-env)
         (only-in "../error.rkt" exn:fp? exn:fp-kind)
         (submod "../ir/closure.rkt" for-test)
         (only-in "traits-test.rkt" items))

(define e (make-env '()))

;; outcome : (-> Any) -> Outcome   a value, or an error's kind and message
(define (outcome thunk)
  (with-handlers ([exn:fp? (lambda (x) (list 'raise (exn:fp-kind x) (exn-message x)))]
                  [exn:fail? (lambda (x) (list 'crash (exn-message x)))])
    (list 'value (thunk))))
(define (as-coll r) (if (or (pair? r) (null? r)) r (list r)))
;; forms : Coll -> (listof R)   every form a collection can take
(define (forms coll) (if (and (pair? coll) (null? (cdr coll))) (list coll (car coll)) (list coll)))

;; the pool: nothing, each item, some pairs and threes
(define singles (map list items))
(define several
  (append (for/list ([x (in-list items)] [y (in-list (cdr items))]) (list x y))
          (for/list ([x (in-list items)] [k (in-naturals)] #:when (zero? (modulo k 7))) (list x x x))))
(define pool (append (list '()) singles several))
;; a smaller pool for pairs of operands: every kind once, the Booleans and texts all
(define small
  (append (list '())
          (for/list ([c (in-list singles)] [k (in-naturals)]
                     #:when (or (zero? (modulo k 3)) (boolean? (car c)) (string? (car c))))
            c)
          (take several 12)))

;; an operand that answers a chosen R: a marker Expr, compiled by `sub` to a closure reading a box
(define (operand) (let ([b (box '())]) (values (ir-lit 0 #f #f) b (lambda (f env) (unbox b)))))

(define differences '())
(define compared 0)
(define (compare! what r-thunk impl-thunk)
  (set! compared (add1 compared))
  (define got (match (outcome r-thunk) [(list 'value r) (list 'value (if (boolean? r) r (as-coll r)))] [o o]))
  (define want (outcome impl-thunk))
  (define want* (match want [(list 'value (list (? boolean? b))) #:when (boolean? (cadr got)) (list 'value b)] [o o]))
  (unless (equal? got want*)
    (set! differences (cons (list what got want) differences))))

;; ---- one operand --------------------------------------------------------------------------------
(define (unary-form op [lazy? #f])
  (define-values (x b c) (operand))
  (define known (if lazy? (compile-exists c) (compile-known-call op (list x) (lambda (_) c))))
  (define impl (operation op))
  (for* ([coll (in-list pool)] [r (in-list (forms coll))])
    (set-box! b r)
    (compare! (list op r)
              (lambda () (known 'focus e))
              (lambda () (if lazy? (impl (list (done coll)) '() e ev-r) (impl e coll))))))

(test-case "empty, count, not, exists() answer as their implementations do, whatever form the value has"
  (check-true unboxed?)
  (for ([op '(fp.empty fp.count fp.not)]) (unary-form op))
  (unary-form 'fp.exists #t)
  (check-equal? differences '())
  (check-true (> compared 1000)))

(test-case "the truth test is the truth operation's"
  (define b (box '()))
  (define truth (compile-truth-of (lambda (f env) (unbox b))))
  (define impl (operation 'fp.is-true))
  (for* ([coll (in-list pool)] [r (in-list (forms coll))])
    (set-box! b r)
    (compare! (list 'fp.is-true r) (lambda () (truth 'focus e)) (lambda () (impl e coll))))
  (check-equal? differences '()))

;; ---- two operands -------------------------------------------------------------------------------
(test-case "= and != of every pair of values, in every form"
  (for ([op '(fp.op.= fp.op.!=)])
    (define-values (x bx cx) (operand))
    (define-values (y by cy) (let-values ([(y b c) (operand)]) (values (ir-lit 1 #f #f) b c)))
    (define known (compile-known-call op (list x y) (lambda (o) (if (eq? o x) cx cy))))
    (define impl (operation op))
    (for* ([a (in-list small)] [b (in-list small)] [ra (in-list (forms a))] [rb (in-list (forms b))])
      (set-box! bx ra) (set-box! by rb)
      (compare! (list op ra rb) (lambda () (known 'focus e)) (lambda () (impl e a b)))))
  (check-equal? differences '()))

(test-case "= and != with a literal text on either side"
  (for* ([op '(fp.op.= fp.op.!=)] [text '("final" "" "abc" "1")] [lit-first? '(#f #t)])
    (define-values (x bx cx) (operand))
    (define lit (ir-lit text #f #f))
    (define known (compile-known-call op (if lit-first? (list lit x) (list x lit)) (lambda (o) cx)))
    (define impl (operation op))
    (for* ([a (in-list (cons (list text) pool))] [ra (in-list (forms a))])
      (set-box! bx ra)
      (compare! (list op text ra) (lambda () (known 'focus e))
                (lambda () (if lit-first? (impl e (list text) a) (impl e a (list text)))))))
  (check-equal? differences '()))

(test-case "< > <= >= and implies of every pair of values, in every form"
  (for ([op '(fp.op.< fp.op.> fp.op.<= fp.op.>= fp.op.implies)])
    (define-values (x bx cx) (operand))
    (define-values (y by cy) (let-values ([(y b c) (operand)]) (values (ir-lit 1 #f #f) b c)))
    (define known (compile-known-call op (list x y) (lambda (o) (if (eq? o x) cx cy))))
    (define impl (operation op))
    (for* ([a (in-list small)] [b (in-list small)] [ra (in-list (forms a))] [rb (in-list (forms b))])
      (set-box! bx ra) (set-box! by rb)
      (compare! (list op ra rb) (lambda () (known 'focus e)) (lambda () (impl e a b)))))
  (check-equal? differences '()))

(test-case "and, or: the same answer, and the right operand read exactly when the implementation reads it"
  (for ([op '(fp.op.and fp.op.or)])
    (define impl (operation op))
    (define bx (box '())) (define by (box '()))
    (define reads 0)
    (define known (compile-logic op impl (lambda (f env) (unbox bx)) (lambda (f env) (set! reads (add1 reads)) (unbox by))))
    (for* ([a (in-list small)] [b (in-list small)] [ra (in-list (forms a))] [rb (in-list (forms b))])
      (set-box! bx ra) (set-box! by rb)
      (set! reads 0)
      (define got (outcome (lambda () (as-coll (known 'focus e)))))
      (define got-reads reads)
      (set! reads 0)
      (define want (outcome (lambda () (impl (list (done a) (lambda (f env) (set! reads (add1 reads)) b)) '() e ev-r))))
      (set! compared (add1 compared))
      (unless (and (equal? got want) (= got-reads reads))
        (set! differences (cons (list op ra rb got got-reads want reads) differences)))))
  (check-equal? differences '()))

(test-case "the type operations of a known type"
  (for* ([op '(fp.ofType/fast fp.op.as/fast fp.op.is/fast)]
         [type '(Quantity Coding CodeableConcept Reference Patient Observation Resource DomainResource Element string code boolean)])
    (define-values (x b c) (operand))
    (define tl (ir-lit type #f #f))
    (define known (compile-known-call op (list x tl) (lambda (_) c)))
    (define impl (operation op))
    (when known                                             ; a type the registry does not know has no form here
      (for* ([coll (in-list pool)] [r (in-list (forms coll))])
        (set-box! b r)
        (compare! (list op type r) (lambda () (known 'focus e)) (lambda () (impl e coll (list type)))))))
  (check-equal? differences '())
  (printf "  unboxed forms: ~a comparisons with the catalogue's implementations, ~a differ\n" compared (length differences)))
