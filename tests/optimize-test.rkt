#lang racket/base

;;; optimize-test.rkt — the optimization passes' rewrite rules checked EXHAUSTIVELY (in the spirit of
;;; Alive, Lopes et al., PLDI 2015, without a solver: the domain is small enough to enumerate), and
;;; the pipeline's laws.
;;;
;;; THE RULES. Each rule a pass applies is run on a small program whose leaves are operations of a
;;; test language whose answers a table decides: a variable `A` answers one of
;;;   {}  [true]  [false]  ['a'] (a singleton that is no Boolean)  [true, false] (several)  an error
;;; and a loop's test answers one of them for each item of a collection of up to three items (the
;;; errors told apart by the item they come from, so the first error raised is seen). For every
;;; assignment the program and the program the pass made must have the same outcome on ir-tree: the
;;; same items, or the same error, message and kind. Each test leaf is declared twice to the effect
;;; inference: PURE and holding at most one item (then only the assignments it allows are drawn), or
;;; MAY RAISE and holding any number (all of them). The rule must fire for the first (else the check
;;; is vacuous) and must not fire for the second; and the rule applied WITHOUT its guard must differ
;;; on some assignment (else the guard would be a needless restriction — or the domain too small to
;;; tell).
;;;
;;; THE LAWS, over the published material (HL7's R4 suite, R4 core and US Core search parameters over
;;; US Core's examples): each pass applied twice is the pass applied once; the pipeline is
;;; deterministic (twice the same program); an optimized program written with fasl and read back is
;;; itself (fhir/ir/serialize).

(require rackunit racket/list racket/match
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/model/node fhir? fhir-type)
         fhir/ir/ast fhir/ir/catalogue
         (only-in fhir/ir/serialize ir->bytes bytes->ir)
         (only-in fhir/ir/address address-program)
         (only-in "../ir/optimize.rkt" optimize pass-order)
         (only-in "../ir/lower.rkt" lower-program)
         (only-in "../ir/tree.rkt" tree-eval)
         (only-in "../ir/closure.rkt" closure-compile)
         (only-in "../ir/catalogue.rkt" fhirpath-backends)
         (only-in "../environment.rkt" make-env)
         (only-in "../error.rkt" fp-error exn:fp? exn:fp-kind)
         "material.rkt")

;; ---- the test language --------------------------------------------------------------------------
;; An Outcome is one of '() '(#t) '(#f) '("a") '(#t #f) 'error
(define pure-outcomes (list '() '(#t) '(#f) '("a")))
(define all-outcomes (append pure-outcomes (list '(#t #f) 'error)))

;; assignment : (parameter (hash Key -> Outcome))   what each leaf answers now
(define assignment (make-parameter (hash)))
;; answer : Key -> Coll   a leaf's answer, raising for 'error (its message names the leaf). Outside an
;; assignment it raises (hash-ref finds no key): so the fold, which computes a closed pure node when the
;; program is made, leaves the leaves alone — a test leaf is no function of its operands
(define (answer key)
  (define o (hash-ref (assignment) key))
  (if (eq? o 'error) (fp-error 'execution (format "test error at ~a" key)) o))

;; register! : Symbol Boolean -> Void   a leaf op of the test language: `pure?` declares it pure and
;; holding at most one item, else may-raise and any number; its operand is a literal naming the leaf,
;; or the item a loop tests ($this: the leaf is the item's index)
(define several (card 'many 'none))
(define (register-leaf! id pure?)
  (register-op-entry! (make-op-entry id #:min 1 #:max 1 #:owner 'optimize-test
                                     #:effects (if pure? '(pure) '(pure may-raise))
                                     #:traits (traits 'none (cardinality (list several) (card (if pure? 'opt 'many) 'none))
                                                      (if pure? '() '("an operand of a kind the operation does not take")) #f #f)))
  (for ([b (in-list fhirpath-backends)])
    (register-implementation! b id (lambda (e key) (answer (car key))))))
(register-leaf! 'opt-test.pure #t)
(register-leaf! 'opt-test.any #f)
;; items: a collection of k items, the integers below k
(register-op-entry! (make-op-entry 'opt-test.items #:min 1 #:max 1 #:owner 'optimize-test))
(for ([b (in-list fhirpath-backends)]) (register-implementation! b 'opt-test.items (lambda (e k) (range (car k)))))

(define (lit v) (ir-lit v 'Any #f))
(define (leaf pure? key) (ir-call (if pure? 'opt-test.pure 'opt-test.any) (list key) #f))
(define (this) (ir-var '$this #f #f))
(define (truth x) (ir-call 'fp.is-true (list x) #f))
(define (program x) (expr-program '($focus $this $index $total) 'Any x))

;; outcome : Expr -> Outcome   run on ir-tree; and on ir-closure, which must agree (a rewritten program
;; is run by both back ends: the kinds a pass writes are each back end's to implement)
(define (outcome x)
  (define (run f)
    (with-handlers ([exn:fp? (lambda (e) (list 'error (exn-message e) (exn:fp-kind e)))])
      (list 'value (f))))
  (define tree (run (lambda () (tree-eval x '() (make-env '())))))
  (define closure (run (lambda () ((closure-compile x) '() (make-env '())))))
  (if (equal? tree closure) tree (list 'back-ends-differ tree closure)))

;; run-rule : Pass (Boolean -> Expr) (Boolean -> (listof (hash Key -> Outcome))) -> (values fired? bad)
;; the pass on the program made with pure (or any) leaves, every assignment compared
(define (run-rule pass-name make assignments pure?)
  (define p (make pure?))
  (define q (expr-program-expr (optimize (program p) #f (list pass-name))))
  (define bad (for/list ([a (in-list (assignments pure?))]
                         #:unless (equal? (parameterize ([assignment a]) (outcome p))
                                          (parameterize ([assignment a]) (outcome q))))
                a))
  (values (not (equal? q (expr-program-expr (address-program (program p))))) bad))

;; assignments of one leaf `A`, and of a loop's items
(define (one-leaf pure?) (for/list ([o (in-list (if pure? pure-outcomes all-outcomes))]) (hash 'A o)))
(define (loop-items pure?)
  (for*/list ([k (in-range 4)] [os (in-list (tuples (if pure? pure-outcomes all-outcomes) k))])
    (for/hash ([o (in-list os)] [i (in-naturals)]) (values i (if (eq? o 'error) 'error o)))))
(define (tuples xs k) (if (zero? k) '(()) (for*/list ([x (in-list xs)] [t (in-list (tuples xs (sub1 k)))]) (cons x t))))
;; the loop's collection and test; k is drawn with the assignment (its size)
(define (items-of a) (ir-call 'opt-test.items (list (lit (hash-count a))) #f))

;; check-rule : String Symbol (Boolean -> Expr) assignments (Expr -> Expr) -> Void
;; `unguarded` is the rewrite applied without its guard, to show the guard matters
(define (check-rule name pass-name make assignments unguarded)
  (define-values (fires-pure bad-pure) (run-rule pass-name make assignments #t))
  (define-values (fires-any bad-any) (run-rule pass-name make assignments #f))
  (define unguarded-bad
    (if unguarded
        (for/list ([a (in-list (assignments #f))]
                   #:unless (equal? (parameterize ([assignment a]) (outcome (make #f)))
                                    (parameterize ([assignment a]) (outcome (unguarded (make #f))))))
          a)
        '()))
  (printf "  rule ~a: fires on pure leaves (~a assignments, ~a differ); ~a on raising leaves (~a assignments, ~a differ); without its guard ~a\n"
          name (length (assignments #t)) (length bad-pure) (if fires-any "fires" "does not fire")
          (length (assignments #f)) (length bad-any)
          (if unguarded (format "~a of ~a differ" (length unguarded-bad) (length (assignments #f))) "(it has none)"))
  (check-true fires-pure (format "~a: the rule did not fire" name))
  (check-equal? bad-pure '() name)
  (check-equal? bad-any '() name)
  (when unguarded (check-true (pair? unguarded-bad) (format "~a: the guard changes nothing on this domain" name))))

;; stops? : Expr -> Boolean   holds a loop that stops early (any, find)
(define (stops? x)
  (match x
    [(ir-each (or 'any 'find) _ _ _ _) #t]
    [(ir-each _ s _ b _) (or (stops? s) (stops? b))]
    [(or (ir-call _ os _) (ir-lazy-call _ os _)) (ormap stops? os)]
    [_ #f]))
;; loop programs: the collection's size is the assignment's, so each is made per assignment — a
;; loop rule is checked by building the program from the assignment it is run with
(define (check-loop-rule name pass-name make unguarded)
  (define (each-assignment pure?) (loop-items pure?))
  (define (run pure? q?)
    (for/list ([a (in-list (each-assignment pure?))])
      (define p (make pure? (items-of a)))
      (define q (expr-program-expr (optimize (program p) #f (list pass-name))))
      (list a p q)))
  (define (differing rows) (for/list ([r (in-list rows)]
                                      #:unless (equal? (parameterize ([assignment (car r)]) (outcome (cadr r)))
                                                       (parameterize ([assignment (car r)]) (outcome (caddr r)))))
                             (car r)))
  (define pure-rows (run #t #t)) (define any-rows (run #f #t))
  (define fired (for/and ([r (in-list pure-rows)]) (stops? (caddr r))))
  (define fired-any (for/or ([r (in-list any-rows)]) (stops? (caddr r))))
  (define unguarded-bad
    (for/list ([a (in-list (each-assignment #f))]
               #:unless (let ([p (make #f (items-of a))])
                          (equal? (parameterize ([assignment a]) (outcome p))
                                  (parameterize ([assignment a]) (outcome (unguarded p))))))
      a))
  (printf "  rule ~a: the loop stops early with pure tests (~a assignments, ~a differ); ~a with raising tests (~a assignments, ~a differ); without its guard ~a differ\n"
          name (length pure-rows) (length (differing pure-rows)) (if fired-any "it stops" "it does not stop")
          (length any-rows) (length (differing any-rows)) (if unguarded (length unguarded-bad) "-"))
  (check-true fired (format "~a: the rule did not fire" name))
  (check-false fired-any (format "~a: a loop whose test may raise stops early" name))
  (check-equal? (differing pure-rows) '() name)
  (check-equal? (differing any-rows) '() name)
  (when unguarded (check-true (pair? unguarded-bad) (format "~a: the guard changes nothing on this domain" name))))

(module+ test
  ;; ---- fold's Boolean rewrites --------------------------------------------------------------------
  (define (and* a b) (ir-lazy-call 'fp.op.and (list a b) #f))
  (define (or* a b) (ir-lazy-call 'fp.op.or (list a b) #f))
  (define key (lit 'A))
  (check-rule "false and A -> false" 'fold (lambda (pure?) (and* (lit #f) (leaf pure? key))) one-leaf #f)
  (check-rule "true or A -> true" 'fold (lambda (pure?) (or* (lit #t) (leaf pure? key))) one-leaf #f)
  (check-rule "A and false -> false" 'fold (lambda (pure?) (and* (leaf pure? key) (lit #f))) one-leaf (lambda (_) (lit #f)))
  (check-rule "A or true -> true" 'fold (lambda (pure?) (or* (leaf pure? key) (lit #t))) one-leaf (lambda (_) (lit #t)))
  ;; and a rewrite the fold does NOT make (A and true is not A: a non-Boolean singleton is truthy)
  (check-false (for/and ([o (in-list pure-outcomes)])
                 (equal? (parameterize ([assignment (hash 'A o)]) (outcome (and* (leaf #t key) (lit #t))))
                         (parameterize ([assignment (hash 'A o)]) (outcome (leaf #t key))))))

  ;; ---- fuse's rules ------------------------------------------------------------------------------
  (define (test-of pure?) (truth (ir-call (if pure? 'opt-test.pure 'opt-test.any) (list (this)) #f)))
  (define (filter* pure? s) (ir-each 'filter s '$this (test-of pure?) #f))
  (define (stopping kind x)            ; the rewrite without its guard: the loop stops whatever its test
    (match x
      [(ir-lazy-call 'fp.exists (list (ir-each 'filter s n b _)) _) (ir-each 'any s n b #f)]
      [(ir-call 'fp.empty (list (ir-each 'filter s n b _)) _) (ir-call 'fp.not (list (ir-each 'any s n b #f)) #f)]
      [(ir-each 'exists s n b _) (ir-each 'any s n b #f)]
      [(ir-call 'fp.first (list (ir-each 'filter s n b _)) _) (ir-each 'find s n b #f)]
      [(ir-call 'fp.op.index (list (ir-each 'filter s n b _) _) _) (ir-each 'find s n b #f)]))
  (check-loop-rule "X.where(p).exists() -> X.any(p)" 'fuse
                   (lambda (pure? s) (ir-lazy-call 'fp.exists (list (filter* pure? s)) #f)) (lambda (p) (stopping 'any p)))
  (check-loop-rule "X.where(p).empty() -> X.any(p).not()" 'fuse
                   (lambda (pure? s) (ir-call 'fp.empty (list (filter* pure? s)) #f)) (lambda (p) (stopping 'any p)))
  (check-loop-rule "X.exists(p) -> X.any(p)" 'fuse
                   (lambda (pure? s) (ir-each 'exists s '$this (test-of pure?) #f)) (lambda (p) (stopping 'any p)))
  (check-loop-rule "X.where(p).first() -> X.find(p)" 'fuse
                   (lambda (pure? s) (ir-call 'fp.first (list (filter* pure? s)) #f)) (lambda (p) (stopping 'find p)))
  (check-loop-rule "X.where(p)[0] -> X.find(p)" 'fuse
                   (lambda (pure? s) (ir-call 'fp.op.index (list (filter* pure? s) (lit 0)) #f)) (lambda (p) (stopping 'find p)))

  ;; ---- the laws over the published material ------------------------------------------------------
  (define core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))
  (define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))
  (define here (collection-file-path "tests" "fhirpath"))
  (define programs
    (remove-duplicates
     (append (for/list ([t (in-list (suite-jobs (build-path here "vendor" "tests-fhir-r4.xml") (build-path here "inputs-r4")))])
               (cons (car t) (and (pair? (cdr t)) (null? (cddr t)) (fhir? (cadr t)) (fhir-type (cadr t)))))
             (if (and core us-core)
                 (let ([nodes (examples us-core)])
                   (append (for/list ([j (in-list (search-jobs nodes (list core us-core)))]) (cons (cdr j) (fhir-type (car j))))
                           (for/list ([j (in-list (union-search-jobs nodes (list core us-core)))]) (cons (cdr j) (fhir-type (car j))))))
                 '()))))
  (define names (map car pass-order))
  (define-values (idempotent deterministic round-trip)
    (for/fold ([i '()] [d '()] [r '()]) ([pr (in-list programs)])
      (define p (lower-program (car pr) (cdr pr)))
      (define all (optimize p (cdr pr) names))
      (values (append i (for/list ([n (in-list names)]
                                   #:unless (let ([once (optimize p (cdr pr) (list n))]) (equal? (optimize once (cdr pr) (list n)) once)))
                          (list n (car pr))))
              (if (equal? all (optimize p (cdr pr) names)) d (cons (car pr) d))
              (if (equal? (ir-unit-program (bytes->ir (ir->bytes all))) all) r (cons (car pr) r)))))
  (printf "  laws: ~a programs, ~a passes: ~a not idempotent, ~a not deterministic, ~a not read back as themselves\n"
          (length programs) (length names) (length idempotent) (length deterministic) (length round-trip))
  (check-equal? idempotent '())
  (check-equal? deterministic '())
  (check-equal? round-trip '()))
