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
         (only-in fhir/ir/check dialect)
         (submod "../error.rkt" unchecked)
         (submod "../functions.rkt" unchecked)
         (only-in (submod "../operators.rkt" unchecked) apply-binop apply-unary)
         (only-in "../runtime.rkt" eval-typeop eval-typeop/fast index-of-coll)
         (only-in (submod "../environment.rkt" unchecked) env-vars))

(provide fhirpath-backends fhirpath-dialect truth-op causes binary-operators implementation-of operator-id function-id)

;; fhirpath-backends : the back ends these implementations are registered for
(define fhirpath-backends '(ir-tree ir-closure))

;; fhirpath-dialect : what FHIRPath declares of its programs to the verifier (fhir/ir/check): its
;; truth operation, fp.is-true ("is the collection [true]?"), and the operands that are literals —
;; a type test's type specifier (the lowering reads it once: a Symbol, or #f when the argument is
;; none), and the kind and message of fp.fail (the error a program raises is in the program). The
;; implementations are written for those operands only (tests/traits-test.rkt draws them so).
(define truth-op 'fp.is-true)
(define literal-operands
  '((fp.ofType (1 . type)) (fp.is (1 . type)) (fp.as (1 . type)) (fp.op.is (1 . symbol)) (fp.op.as (1 . symbol))
    (fp.fail (-2 . symbol) (-1 . string)) (fp.cells (0 . symbol)) (fp.once (0 . symbol))
    (fp.ofType/fast (1 . type)) (fp.op.is/fast (1 . symbol)) (fp.op.as/fast (1 . symbol))))
(define fhirpath-dialect (dialect 'fhirpath truth-op literal-operands))

;; binary-operators : the operators of operators.rkt's apply-binop (and/or are lazy: short-circuit)
(define binary-operators '(= != ~ !~ and or xor implies < > <= >= + - * / div mod & union in contains))

;; operator-id : Symbol -> Symbol   fp.op.<op>
(define (operator-id op) (string->symbol (format "fp.op.~a" op)))
;; function-id : Symbol -> Symbol   fp.<name>
(define (function-id name) (string->symbol (format "fp.~a" name)))

;; ---- traits, as tables -------------------------------------------------------------------------
;; Every table below is a claim a pass may trust, and tests/traits-test.rkt checks each one against
;; what the implementations do (2026-12-10; the first run found 23 claims wrong, each narrowed here:
;; the notes say which). A function in no table claims nothing of that kind.

;; causes : the causes a FHIRPath operation may raise for, by name (an entry's `raises` are these
;; texts); the test holds each raise to one of them by a predicate over the operands
(define causes
  (hasheq 'several "an operand of several items where one is expected"
          'kind "an operand of a kind the operation does not take"
          'type "a type specifier that names no type, or none"
          'terminology "no terminology service, or one that cannot answer"
          'runaway "a projection that keeps finding items"
          'name-taken "a name that is taken"
          'refused "always: the call the language refuses"))
(define (cause-texts names) (for/list ([n (in-list names)]) (hash-ref causes n)))

;; propagates-subject : an empty subject gives an empty result, raising nothing, whatever the
;; arguments (each within its cardinality). Taken out, because an empty subject with an argument
;; of a kind the function does not take still raises: as conformsTo contains decode difference
;; duration encode endsWith escape extension hasExtension indexOf is lastIndexOf matches matchesFull
;; ofType pathname replace replaceMatches split startsWith unescape (ofType/is/as also raise for a
;; type argument that is none, `x.is(1)`)
(define propagates-subject
  '(first last tail single distinct resolve children descendants where select repeat repeatAll
    skip take upper lower trim length toChars substring abs truncate floor
    ceiling round sqrt exp ln log power toString toInteger toDecimal toBoolean toQuantity toLong toDate
    toDateTime toTime convertsToBoolean convertsToDate convertsToDateTime convertsToDecimal
    convertsToInteger convertsToLong convertsToQuantity convertsToString convertsToTime intersect exclude
    sum min max avg precision lowBoundary highBoundary comparable getValue not
    yearOf monthOf dayOf hourOf minuteOf secondOf millisecondOf timezoneOffsetOf dateOf timeOf
    join type sort trace))
;; one-subject : a subject of several items is an error (they read it as one value)
(define one-subject
  '(upper lower trim length toChars startsWith endsWith contains indexOf lastIndexOf matches matchesFull
    substring replace replaceMatches split escape unescape encode decode truncate floor ceiling round
    toString toInteger toDecimal toBoolean toQuantity toLong toDate toDateTime toTime convertsToBoolean
    convertsToDate convertsToDateTime convertsToDecimal convertsToInteger convertsToLong
    convertsToQuantity convertsToString convertsToTime not iif single as is yearOf monthOf dayOf hourOf
    minuteOf secondOf millisecondOf timezoneOffsetOf dateOf timeOf duration difference))
;; argument-cards : Symbol Natural -> (listof Card)   each argument's cardinality: one value, else an
;; error, unless a table says otherwise. The collections (set functions, a lazy function's
;; projections and branches, a sort key) claim nothing; and so do the arguments these functions read
;; the FIRST item of when given several, where the specification asks for an error (a departure of
;; the engine, kept as it is: comparable convertsToQuantity toQuantity log power round)
(define many-arguments
  '(intersect exclude combine union subsetOf supersetOf comparable convertsToQuantity toQuantity log power
    round sort aggregate coalesce select repeat repeatAll trace))
(define (argument-cards name n)
  (case name
    [(iif) (list (card 'one 'raise) (card 'many 'none) (card 'many 'none))]
    [(defineVariable) (list (card 'one 'raise) (card 'many 'none))]
    [else (for/list ([_ (in-range n)])
            (if (memq name many-arguments) (card 'many 'none) (card 'one 'raise)))]))
;; cannot-raise : functions that raise nothing whatever they are given
(define cannot-raise
  '(first last tail distinct children descendants count empty isDistinct type trace getValue hasValue
    combine union intersect exclude subsetOf supersetOf select resolve today now timeOfDay))
;; order-sensitive : the result, as a bag, depends on the order of an operand's items. Besides the
;; functions that are about order, those that read the first item of a subject of several where the
;; specification asks for an error (abs exp getValue highBoundary ln log lowBoundary power
;; precision sqrt), min and max (of equal items of two kinds, `1` and `1.0`, the first is the
;; answer), those that keep the first of equal items (distinct union intersect repeat: `0 | 0.0` is
;; [0], `0.0 | 0` is [0.0]), and comparable
(define order-sensitive
  '(first last tail skip take join aggregate sort
    abs exp getValue highBoundary ln log lowBoundary power precision sqrt min max
    distinct union intersect repeat comparable))
;; effect-of : Symbol -> (listof Effect)   beyond purity (defineVariable binds a name in the
;; environment's scope: a second call there raises)
(define (effect-of name)
  (case name
    [(today now timeOfDay) '(clock)]
    [(resolve pathname) '(data)]
    [(memberOf subsumes subsumedBy expand validateVS translate weight) '(terminology)]
    [(trace) '(trace)]
    [(defineVariable) '(binds)]
    [else '()]))
;; monoid-of : Symbol -> Monoid | #f   the folds among the functions (min and max are not
;; commutative: of equal items of two kinds the first wins)
(define (monoid-of name)
  (case name
    [(sum count) (monoid 'fp.op.+ (if (eq? name 'count) 0 #f) #f #t)]
    [(min) (monoid 'fp.min #f #f #f)]
    [(max) (monoid 'fp.max #f #f #f)]
    [(allTrue) (monoid 'fp.op.and #t #f #t)]
    [(anyTrue) (monoid 'fp.op.or #f #t #t)]
    [(allFalse) (monoid 'fp.op.and #t #f #t)]    ; over the items negated
    [(anyFalse) (monoid 'fp.op.or #f #t #t)]
    [else #f]))
;; raise-causes : Symbol -> (listof Symbol)   why a function may raise
(define (raise-causes name)
  (cond [(memq name cannot-raise) '()]
        [(memq name '(ofType as is)) '(several type)]
        [(memq name '(memberOf subsumes subsumedBy expand validateVS translate weight)) '(terminology)]
        [(memq name '(where all exists)) '(several)]
        [(eq? name 'repeatAll) '(runaway)]
        [(eq? name 'defineVariable) '(name-taken kind)]
        [else '(several kind)]))

;; at-most-one-result : functions whose answer holds at most one item (a Boolean, a number, a text,
;; one of the subject's items): what fhir/ir/effects reads to settle a test's several-items cause
;; (`X.where(p).exists()` is a test of one Boolean). Added for the optimizer (2026-12-10); held by
;; tests/traits-test.rkt's cardinality property (a result said 'opt holds at most one item)
(define at-most-one-result
  '(exists empty count isDistinct allTrue anyTrue allFalse anyFalse hasValue subsetOf supersetOf not
    first last single
    toString toInteger toDecimal toBoolean toQuantity toLong toDate toDateTime toTime
    convertsToBoolean convertsToDate convertsToDateTime convertsToDecimal convertsToInteger convertsToLong
    convertsToQuantity convertsToString convertsToTime
    length upper lower trim startsWith endsWith contains indexOf lastIndexOf matches matchesFull substring
    replace replaceMatches abs ceiling floor truncate round sqrt exp ln log power
    sum min max avg lowBoundary highBoundary precision today now timeOfDay))

;; function-traits : Symbol Fn -> Traits
(define (function-traits name f)
  (traits (if (memq name propagates-subject) (propagation 'empty '(0)) 'none)
          (cardinality (cons (card (if (memq name one-subject) 'one 'many) (if (memq name one-subject) 'raise 'none))
                             (argument-cards name (fn-max f)))
                       (card (if (memq name at-most-one-result) 'opt 'many) 'none))
          (cause-texts (raise-causes name))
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
;; operator-traits : Symbol -> Traits   = != ~ !~ compare collections item by item (their operands
;; are collections), union joins them, in and contains test one item against a collection; & reads
;; the first item of an operand of several (a departure: the specification asks for an error), so it
;; claims nothing of its operands and is order-sensitive; so is union (of equal items it keeps the
;; first: `0 | 0.0` is [0]), and = and != (they compare two collections item by item, in order).
;; Narrowed for the optimizer (2026-12-10), each held by tests/traits-test.rkt: = and != raise for
;; nothing (they compare whole collections, equality.rkt raises nowhere); and, or, xor and implies
;; raise only for an operand of several items (a non-Boolean singleton is truthy: no kind is
;; refused), and the second operand of and/or is one where it is read (card 'one 'none: no claim of
;; raising, since the first may decide without reading it)
(define (operator-traits op)
  (define positions
    (case op
      [(= != < > <= >= + - * / div mod) '(0 1)]
      [(in) '(0)] [(contains) '(1)]
      [else #f]))
  (define one (card 'one 'raise)) (define many (card 'many 'none))
  (traits (if positions (propagation 'empty positions) 'none)
          (case op
            [(= != ~ !~ &) (cardinality (list many many) (card 'opt 'none))]
            [(union) (cardinality (list many many) (card 'many 'none))]
            [(and or) (cardinality (list one (card 'one 'none)) (card 'opt 'none))]   ; the second is not read when the first decides
            [(in) (cardinality (list one many) (card 'opt 'none))]
            [(contains) (cardinality (list many one) (card 'opt 'none))]
            [else (cardinality (list one one) (card 'opt 'none))])
          (cond [(memq op '(union ~ !~ = !=)) '()]
                [(memq op '(and or xor implies)) (cause-texts '(several))]
                [else (cause-texts '(several kind))])
          (and (memq op '(& union = !=)) #t)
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

(define one (card 'one 'raise)) (define literal (card 'one 'none)) (define many (card 'many 'none))
(define (raising . cards) (traits (propagation 'empty '(0)) (cardinality cards (card 'opt 'none)) (cause-texts '(several kind)) #f #f))
(register! (make-op-entry 'fp.op.neg #:min 1 #:max 1 #:effects '(pure may-raise) #:spec (format "~a#math" spec)
                          #:owner 'fhirpath #:traits (raising one))
           (lambda (e a) (apply-unary '- a)))
(register! (make-op-entry 'fp.op.pos #:min 1 #:max 1 #:spec (format "~a#math" spec) #:owner 'fhirpath
                          #:traits (traits (propagation 'empty '(0)) (cardinality (list many) (card 'many 'none)) '() #f #f))
           (lambda (e a) (apply-unary '+ a)))
(register! (make-op-entry 'fp.op.index #:min 2 #:max 2 #:effects '(pure may-raise) #:spec (format "~a#index-integer-collection" spec)
                          #:owner 'fhirpath #:traits (struct-copy traits (raising many one) [order-sensitive? #t]))
           (lambda (e t i) (index-of-coll t i)))
(register! (make-op-entry 'fp.op.is #:min 2 #:max 2 #:effects '(pure may-raise) #:spec (format "~a#is-type-specifier" spec)
                          #:owner 'fhirpath #:traits (raising one literal))
           (lambda (e x tc) (eval-typeop 'is x (car tc))))
;; `x as T` keeps the items that are T (a filter: the engine's decision, fhirpath/CLAUDE.md), so its
;; operand and result are collections; an unknown T raises even of an empty operand
(register! (make-op-entry 'fp.op.as #:min 2 #:max 2 #:effects '(pure may-raise) #:spec (format "~a#as-type-specifier" spec)
                          #:owner 'fhirpath #:traits (traits 'none (cardinality (list many literal) (card 'many 'none))
                                                             (cause-texts '(several kind)) #f #f))
           (lambda (e x tc) (eval-typeop 'as x (car tc))))
(register! (make-op-entry 'fp.is-true #:min 1 #:max 1 #:effects '(pure may-raise) #:spec (format "~a#singleton-evaluation-of-collections" spec)
                          #:owner 'fhirpath #:traits (traits 'none 'unstated (cause-texts '(several)) #f #f))
           (lambda (e c) (eq? #t (as-sys c))))
(register! (make-op-entry 'fp.fail #:min 2 #:max +inf.0 #:effects '(may-raise) #:spec (format "~a#errors" spec)
                          #:owner 'fhirpath #:traits (traits 'none 'unstated (cause-texts '(refused)) #f #f))
           (lambda (e . colls)
             (define n (length colls))
             (fp-error (car (list-ref colls (- n 2))) (car (list-ref colls (- n 1))))))

;; ---- variants (ir/variants.rkt) -----------------------------------------------------------------
;; An operation the same as another — the same operands, answers, errors and traits (the entry is
;; the base's under another id: tests/traits-test.rkt holds it as it holds every entry) — done
;; another way. The variants pass puts one where the base stands.
;;   fp.ofType/fast fp.op.is/fast fp.op.as/fast   a node's answer remembered by its type
;;                                                (types.rkt node-decider)
(define (variant! base id proc)
  (register! (struct-copy op-entry (op-entry-named base) [id id]) proc))
(variant! 'fp.ofType 'fp.ofType/fast (lambda (e s tc) (of-type-core/fast s (car tc))))
(variant! 'fp.op.is 'fp.op.is/fast (lambda (e x tc) (eval-typeop/fast 'is x (car tc))))
(variant! 'fp.op.as 'fp.op.as/fast (lambda (e x tc) (eval-typeop/fast 'as x (car tc))))

;; ---- a value kept from its first use (ir/hoist.rkt) ---------------------------------------------
;; fp.cells K Y   Y, run in a scope holding a fresh empty cell under the key K (a literal Symbol: an
;;                environment's own variables are named by strings, so no name a program defines is
;;                K). The hoist pass puts it around a loop: one cell for each run of the loop.
;; fp.once K X    X's value: the cell under K holds it once X has answered (computed at its first
;;                use, its error raised there, as it is there; never computed when nothing uses it);
;;                with no such cell, X itself. Both are X's (Y's) own answer whatever the cells hold,
;;                so their traits claim nothing; the hoist pass uses them only where X answers the
;;                same at every use (tests/optimize-test.rkt, the evaluator harness's hoist arms).
;; The cell is put in the scope Y runs in and taken out after: Y's own definitions (a defineVariable
;; in a loop's source) stay where they were made, as without the cell. The scopes Y opens (each item
;; of a loop, a union operand) copy the scope's table, so they hold the same cell.
(define (cell-of e key) (hash-ref (unbox (env-vars e)) key #f))
(register! (make-op-entry 'fp.cells #:min 2 #:max 2 #:lazy? #t #:effects '(pure) #:spec "ir/hoist.rkt"
                          #:owner 'fhirpath #:traits (traits 'none 'unstated '() #f #f))
           (lambda (operands coll e ev)
             (define key (car (ev (car operands) coll e)))
             (define scope (env-vars e))
             (set-box! scope (hash-set (unbox scope) key (box #f)))
             (define v (ev (cadr operands) coll e))
             (set-box! scope (hash-remove (unbox scope) key))
             v))
(register! (make-op-entry 'fp.once #:min 2 #:max 2 #:lazy? #t #:effects '(pure) #:spec "ir/hoist.rkt"
                          #:owner 'fhirpath #:traits (traits 'none 'unstated '() #f #f))
           (lambda (operands coll e ev)
             (define cell (cell-of e (car (ev (car operands) coll e))))
             (cond [(and cell (unbox cell)) => values]
                   [else (define v (ev (cadr operands) coll e))
                         (when cell (set-box! cell v))
                         v])))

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
  ;; extension() is strict to needs.rkt only of a string literal (`{}.extension(5)` raises): the
  ;; trait, which holds whatever the argument, cannot say that, so it says nothing of extension()
  (for ([name (in-list strict)] #:unless (eq? name 'extension))
    (check-true (propagates-empty? (op-entry-named (function-id name)) 0) (format "~a: strict-call? says it propagates nothing" name)))
  (check-false (propagates-empty? (op-entry-named 'fp.extension) 0))
  (check-equal? (length (for/list ([name (in-list (function-names))] #:when (propagates-empty? (op-entry-named (function-id name)) 0)) name))
                (length propagates-subject))
  (check-equal? (op-entry-effects (op-entry-named 'fp.defineVariable)) '(binds may-raise))
  ;; every function of functions.rkt has its entry, and both back ends an implementation
  (check-equal? (length (function-names)) 125)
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
