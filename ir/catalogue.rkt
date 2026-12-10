#lang racket/base

;;; ir/catalogue.rkt — FHIRPath's operations in the Core IR's catalogue (fhir/ir/catalogue), with
;;; the implementations both of fhirpath's IR back ends (ir-tree, ir-closure) run.
;;;
;;; An entry per function of functions.rkt's catalogue (`fp.<name>`, its operands the subject then
;;; the arguments: arity min+1 to max+1), per operator (`fp.op.<op>`), and three of the IR's own:
;;;   fp.op.index   `t[i]`                       fp.op.is / fp.op.as   `x is T`, `x as T` (T a literal)
;;;   fp.op.neg / fp.op.pos   unary - and +      fp.is-true   the truth test of where/all/exists/if
;;;   fp.fail       a call the language refuses (an unknown function, a wrong arity …): its
;;;                 operands but the last two evaluated, then the error the last two name (kind,
;;;                 message) — so it raises when, and as, the evaluators raise
;;; The traits (fhir/ir/catalogue) are stated from the implementations: a table per trait below.
;;;
;;; THE IMPLEMENTATIONS' PROTOCOL (one procedure per id, the same for every FHIRPath back end; it
;;; knows nothing of how a back end represents code):
;;;   eager : (Env Coll …) -> Coll           the environment, then the operands' collections in order
;;;   lazy  : ((listof Operand) Coll Env Evaluator) -> Coll   the operands unevaluated, the focus, the
;;;           environment, and Evaluator : Operand Coll Env -> Coll, which runs one (an IR node for
;;;           the tree walker, a closure for the closure compiler: opaque here)
;;;   fp.is-true : (Env Coll) -> Boolean     a Truth, not a Coll: is the collection [true]?
;;; A function of functions.rkt is reused as it is: an eager one is handed its arguments'
;;; collections, a lazy one its operands and the back end's evaluator (functions.rkt's `ev`).
;;; The type functions read a type specifier, which the lowering gives as a literal Symbol (#f when
;;; the argument is none): ofType/is/as are eager here, over functions.rkt's cores.

(require racket/list
         fhir/ir/catalogue
         (submod "../error.rkt" unchecked)
         (submod "../functions.rkt" unchecked)
         (only-in (submod "../operators.rkt" unchecked) apply-binop apply-unary)
         (only-in "../runtime.rkt" eval-typeop index-of-coll))

(provide fhirpath-backends binary-operators implementation-of operator-id function-id)

;; fhirpath-backends : the back ends these implementations are registered for
(define fhirpath-backends '(ir-tree ir-closure))

;; binary-operators : the operators of operators.rkt's apply-binop (and/or are lazy: short-circuit)
(define binary-operators '(= != ~ !~ and or xor implies < > <= >= + - * / div mod & union in contains))

;; operator-id : Symbol -> Symbol   fp.op.<op>
(define (operator-id op) (string->symbol (format "fp.op.~a" op)))
;; function-id : Symbol -> Symbol   fp.<name>
(define (function-id name) (string->symbol (format "fp.~a" name)))

;; ---- traits, as tables -------------------------------------------------------------------------
;; propagates-subject : an empty subject gives an empty result, raising nothing for it
(define propagates-subject
  '(first last tail single distinct resolve children descendants where select repeat repeatAll extension
    skip take upper lower trim length toChars startsWith endsWith contains indexOf lastIndexOf matches
    matchesFull substring replace replaceMatches split escape unescape encode decode abs truncate floor
    ceiling round sqrt exp ln log power toString toInteger toDecimal toBoolean toQuantity toLong toDate
    toDateTime toTime convertsToBoolean convertsToDate convertsToDateTime convertsToDecimal
    convertsToInteger convertsToLong convertsToQuantity convertsToString convertsToTime intersect exclude
    ofType as is hasExtension sum min max avg precision lowBoundary highBoundary comparable getValue not
    yearOf monthOf dayOf hourOf minuteOf secondOf millisecondOf timezoneOffsetOf dateOf timeOf duration
    difference join type sort trace conformsTo pathname))
;; one-subject : a subject of several items is an error (they read it as one value)
(define one-subject
  '(upper lower trim length toChars startsWith endsWith contains indexOf lastIndexOf matches matchesFull
    substring replace replaceMatches split escape unescape encode decode truncate floor ceiling round
    toString toInteger toDecimal toBoolean toQuantity toLong toDate toDateTime toTime convertsToBoolean
    convertsToDate convertsToDateTime convertsToDecimal convertsToInteger convertsToLong
    convertsToQuantity convertsToString convertsToTime not iif single as is yearOf monthOf dayOf hourOf
    minuteOf secondOf millisecondOf timezoneOffsetOf dateOf timeOf duration difference))
;; many-arguments : the arguments that are collections, not one value
(define many-arguments '(intersect exclude combine union subsetOf supersetOf))
;; cannot-raise : functions that raise nothing whatever they are given
(define cannot-raise
  '(first last tail distinct children descendants count empty isDistinct type trace getValue hasValue
    combine union intersect exclude subsetOf supersetOf select resolve today now timeOfDay))
;; order-sensitive : the result, as a bag, depends on the order of the subject's items
(define order-sensitive '(first last tail skip take join aggregate sort))
;; effect-of : Symbol -> (listof Effect)   beyond purity
(define (effect-of name)
  (case name
    [(today now timeOfDay) '(clock)]
    [(resolve pathname) '(data)]
    [(memberOf subsumes subsumedBy expand validateVS translate) '(terminology)]
    [(trace) '(trace)]
    [else '()]))
;; monoid-of : Symbol -> Monoid | #f   the folds among the functions
(define (monoid-of name)
  (case name
    [(sum count) (monoid 'fp.op.+ (if (eq? name 'count) 0 #f) #f #t)]
    [(min) (monoid 'fp.min #f #f #t)]
    [(max) (monoid 'fp.max #f #f #t)]
    [(allTrue) (monoid 'fp.op.and #t #f #t)]
    [(anyTrue) (monoid 'fp.op.or #f #t #t)]
    [(allFalse) (monoid 'fp.op.and #t #f #t)]    ; over the items negated
    [(anyFalse) (monoid 'fp.op.or #f #t #t)]
    [else #f]))
;; raise-cause : Symbol -> String   why a function may raise
(define (raise-cause name)
  (cond [(memq name one-subject) "a subject or an argument of several items where one is expected"]
        [(memq name '(ofType as is)) "an argument that is no type specifier, or names no type"]
        [(memq name '(memberOf subsumes subsumedBy expand validateVS translate)) "no terminology service, or one that cannot answer"]
        [(memq name '(where all exists iif)) "a test that answers several items"]
        [(eq? name 'repeatAll) "a projection that keeps finding items"]
        [(eq? name 'defineVariable) "a name that is taken"]
        [else "an operand of a kind the function does not take"]))

;; function-traits : Symbol Fn -> Traits
(define (function-traits name f)
  (define n-args (if (eqv? (fn-max f) +inf.0) 1 (fn-max f)))
  (traits (if (memq name propagates-subject) (propagation 'empty '(0)) 'none)
          (cardinality (cons (card (if (memq name one-subject) 'one 'many) (if (memq name one-subject) 'raise 'none))
                             (for/list ([_ (in-range n-args)])
                               (if (memq name many-arguments) (card 'many 'none) (card 'one 'raise))))
                       (card 'many 'none))
          (if (memq name cannot-raise) '() (list (raise-cause name)))
          (and (memq name order-sensitive) #t)
          (monoid-of name)))

;; ---- registration ------------------------------------------------------------------------------
(define spec "http://hl7.org/fhirpath/")

;; register! : Symbol Procedure OpEntry -> Void   the entry, and its implementation for every back end
(define (register! entry proc)
  (register-op-entry! entry)
  (for ([b (in-list fhirpath-backends)]) (register-implementation! b (op-entry-id entry) proc)))

;; implementation-of : Symbol -> Procedure | #f   the procedure registered for an id
(define (implementation-of id) (implementation 'ir-tree id))

;; the functions ---------------------------------------------------------------------------------
(define type-functions '(ofType is as))
(for ([name (in-list (function-names))])
  (define f (function-entry name))
  (define proc (fn-proc f))
  (define typed? (memq name type-functions))
  (define lazy? (and (fn-lazy? f) (not typed?)))
  (define tr (function-traits name f))
  (define fx (append (if (null? (effect-of name)) '(pure) (effect-of name))
                     (if (null? (traits-raises tr)) '() '(may-raise))))
  (define entry (make-op-entry (function-id name) #:min (add1 (fn-min f)) #:max (add1 (fn-max f)) #:lazy? lazy?
                               #:effects fx #:spec (format "~a~a()" spec name) #:owner 'fhirpath #:traits tr))
  (register! entry
             (cond
               [typed? (define core (case name [(ofType) of-type-core] [(is) is-core] [(as) as-core]))
                       (lambda (e s tc) (core s (car tc)))]
               [lazy? (lambda (operands coll e ev) (proc (ev (car operands) coll e) (cdr operands) e ev))]
               [else (lambda (e s . args) (proc s args e #f))])))

;; the operators ---------------------------------------------------------------------------------
;; operator-traits : Symbol -> Traits
(define (operator-traits op)
  (define positions
    (case op
      [(= != < > <= >= + - * / div mod) '(0 1)]
      [(in) '(0)] [(contains) '(1)]
      [else #f]))
  (traits (if positions (propagation 'empty positions) 'none)
          (cardinality (list (card 'one 'raise) (card 'one 'raise)) (card 'opt 'none))
          (if (memq op '(union ~ !~)) '() (list "an operand of several items, or of a kind the operator does not take"))
          #f
          (case op [(and) (monoid 'fp.op.and #t #f #t)] [(or) (monoid 'fp.op.or #f #t #t)] [else #f])))

(for ([op (in-list binary-operators)])
  (define lazy? (and (memq op '(and or)) #t))
  (define tr (operator-traits op))
  (register! (make-op-entry (operator-id op) #:min 2 #:max 2 #:lazy? lazy?
                            #:effects (if (null? (traits-raises tr)) '(pure) '(pure may-raise))
                            #:spec (format "~a#operations" spec) #:owner 'fhirpath #:traits tr)
             (case op
               ;; and/or short-circuit, as the evaluators do: an unreached operand raises nothing
               [(and) (lambda (operands coll e ev)
                        (define lv (ev (car operands) coll e))
                        (if (equal? lv (list #f)) (list #f) (apply-binop 'and lv (ev (cadr operands) coll e))))]
               [(or) (lambda (operands coll e ev)
                       (define lv (ev (car operands) coll e))
                       (if (equal? lv (list #t)) (list #t) (apply-binop 'or lv (ev (cadr operands) coll e))))]
               [else (lambda (e a b) (apply-binop op a b))])))

(define may-raise-traits (traits 'none 'unstated '("an operand of several items, or of a kind the operator does not take") #f #f))
(register! (make-op-entry 'fp.op.neg #:min 1 #:max 1 #:effects '(pure may-raise) #:spec (format "~a#math" spec)
                          #:owner 'fhirpath #:traits (struct-copy traits may-raise-traits [propagates (propagation 'empty '(0))]))
           (lambda (e a) (apply-unary '- a)))
(register! (make-op-entry 'fp.op.pos #:min 1 #:max 1 #:spec (format "~a#math" spec) #:owner 'fhirpath
                          #:traits (traits (propagation 'empty '(0)) 'unstated '() #f #f))
           (lambda (e a) (apply-unary '+ a)))
(register! (make-op-entry 'fp.op.index #:min 2 #:max 2 #:effects '(pure may-raise) #:spec (format "~a#index-integer-collection" spec)
                          #:owner 'fhirpath #:traits (struct-copy traits may-raise-traits [propagates (propagation 'empty '(0))]))
           (lambda (e t i) (index-of-coll t i)))
(register! (make-op-entry 'fp.op.is #:min 2 #:max 2 #:effects '(pure may-raise) #:spec (format "~a#is-type-specifier" spec)
                          #:owner 'fhirpath #:traits (struct-copy traits may-raise-traits [propagates (propagation 'empty '(0))]))
           (lambda (e x tc) (eval-typeop 'is x (car tc))))
(register! (make-op-entry 'fp.op.as #:min 2 #:max 2 #:effects '(pure may-raise) #:spec (format "~a#as-type-specifier" spec)
                          #:owner 'fhirpath #:traits (struct-copy traits may-raise-traits [propagates (propagation 'empty '(0))]))
           (lambda (e x tc) (eval-typeop 'as x (car tc))))
(register! (make-op-entry 'fp.is-true #:min 1 #:max 1 #:effects '(pure may-raise) #:spec (format "~a#singleton-evaluation-of-collections" spec)
                          #:owner 'fhirpath #:traits (traits 'none 'unstated '("a collection of several items") #f #f))
           (lambda (e c) (eq? #t (as-sys c))))
(register! (make-op-entry 'fp.fail #:min 2 #:max +inf.0 #:effects '(may-raise) #:spec (format "~a#errors" spec)
                          #:owner 'fhirpath #:traits (traits 'none 'unstated '("always: the call the language refuses") #f #f))
           (lambda (e . colls)
             (define n (length colls))
             (fp-error (car (list-ref colls (- n 2))) (car (list-ref colls (- n 1))))))

(module+ test
  (require rackunit (only-in (submod "../environment.rkt" unchecked) make-env)
           (only-in (submod "../needs.rkt" for-ir) strict-call?)
           (only-in "../parser/ast.rkt" fp-lit fp-invoke))
  ;; the traits agree with needs.rkt's `strict-call?` (the Need analysis relies on it): a call it
  ;; takes to answer nothing, raising nothing, of nothing, propagates an empty subject. The traits
  ;; say it of more functions than strict-call? lists (it lists those whose items are the
  ;; subject's, which is what a Need follows)
  (define argument-shapes (list '() (list (fp-lit 1)) (list (fp-lit "u")) (list (fp-invoke #f 'x))))
  (define strict
    (for*/list ([name (in-list (function-names))] #:when (for/or ([a (in-list argument-shapes)]) (strict-call? name a)))
      name))
  (check-equal? (length strict) 14)
  (for ([name (in-list strict)])
    (check-true (propagates-empty? (op-entry-named (function-id name)) 0) (format "~a: strict-call? says it propagates nothing" name)))
  (check-equal? (length (for/list ([name (in-list (function-names))] #:when (propagates-empty? (op-entry-named (function-id name)) 0)) name))
                (length propagates-subject))
  ;; every function of functions.rkt has its entry, and both back ends an implementation
  (check-equal? (length (function-names)) 124)
  (for ([name (in-list (function-names))])
    (define e (op-entry-named (function-id name)))
    (check-not-false e (format "~a has no entry" name))
    (for ([b (in-list fhirpath-backends)]) (check-not-false (implementation b (function-id name)))))
  (for ([op (in-list binary-operators)]) (check-not-false (op-entry-named (operator-id op))))
  (check-true (op-entry-lazy? (op-entry-named 'fp.where)))
  (check-false (op-entry-lazy? (op-entry-named 'fp.ofType)) "a type specifier is a literal in the IR")
  (check-equal? (op-entry-min (op-entry-named 'fp.substring)) 2)
  (check-equal? (op-entry-max (op-entry-named 'fp.substring)) 3)
  (check-equal? (op-entry-effects (op-entry-named 'fp.now)) '(clock))
  (check-equal? (op-entry-effects (op-entry-named 'fp.first)) '(pure))
  ;; the implementations, as a back end calls them
  (check-equal? ((implementation-of 'fp.first) #f '(1 2)) '(1))
  (check-equal? ((implementation-of 'fp.op.+) #f '(1) '(2)) '(3))
  (check-equal? ((implementation-of 'fp.substring) #f '("abcdef") '(2) '(2)) '("cd"))
  (check-equal? ((implementation-of 'fp.iif) (list '(1) '(#t) '("yes") '("no")) '() (make-env '(1))
                                             (lambda (operand coll e) operand))
                '("yes"))
  (check-true ((implementation-of 'fp.is-true) #f '(#t)))
  (check-false ((implementation-of 'fp.is-true) #f '("x")))
  (check-exn #rx"expected a singleton" (lambda () ((implementation-of 'fp.is-true) #f '(#t #t))))
  (check-exn #rx"fhirpath: unknown function nope[(][)]"
             (lambda () ((implementation-of 'fp.fail) #f '(1) '(semantic) '("unknown function nope()")))))
