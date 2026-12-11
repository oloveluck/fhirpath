#lang racket/base

;;; evaluator-harness.rkt — every evaluator against the tree walker, result by result.
;;;
;;; The tree walker (`fp-eval/tree`) is the reference; the compiled evaluator (`fp-eval/compiled`),
;;; the procedure a consumer holds (`fhirpath-procedure`), and the Core IR's two back ends (ir.rkt:
;;; ir-tree and ir-closure, directly, through a procedure, and through fhir/ir/backend's generic
;;; route with a sink; ir-chez, the code generator, directly, through a procedure, erased, split and
;;; with the passes) must give the SAME outcome everywhere: the same items (equal?) or the same
;;; error (its message). An Outcome is (list 'value items) or (list 'error message). The arms are
;;; run by fhir/ir/harness's `differential`, which also verifies (fhir/ir/check) the program each
;;; job lowers to. The caller has required the FHIR version's types.

(require rackunit racket/list racket/promise
         (only-in fhir/model/node fhir? fhir-type)
         (only-in "../analyze.rkt" analyze)
         (only-in "../environment.rkt" make-env)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value)
         (only-in "../needs.rkt" fhirpath-needs need-met?)
         (only-in "../eval.rkt" fp-eval/tree fp-eval/compiled fp-eval/ir fhirpath-procedure/evaluator eval-fhirpath)
         (only-in "../ir.rkt" lowered tiered-direct)
         (only-in fhir/ir/harness differential ir-case report-differences report-text)
         (only-in "../error.rkt" exn:fp? exn:fp-kind)
         (only-in fhir/ir/backend compile-program run-to-list compiled-direct)
         (only-in "../ir/chez.rkt" current-split-size)
         (only-in fhir/ir/check verify)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in "../ir/lower.rkt" lower-program)
         (only-in "../ir/catalogue.rkt" fhirpath-dialect)
         (only-in "../ir/optimize.rkt" optimize pass-order current-ir-passes)
         (only-in "../ir.rkt" [lowered lowered/passes]))

;; all-passes : the names of every optimization pass, in order
(define all-passes (map car pass-order))

(provide compare-evaluators check-needs check-tlp check-step-types check-effects arms verified run-arm root-type opt-arms chez-arms)

;; verified : ast Symbol|#f -> (listof Problem)   the program an expression lowers to for a focus of
;; this type, held to everything the verifier can ask: addressed, FHIRPath's dialect (the truth rule,
;; the fail op's literals), every operation implemented for both back ends, every step held to the
;; type it names. (`lowered` refuses a program that does not verify; this says why, as data.)
(define (verified ast type)
  (with-handlers ([exn:fail? (lambda (e) (list (exn-message e)))])
    (define p (lower-program ast type))
    (define q (optimize p type all-passes))         ; and through every optimization pass
    (append (verify p #:addressed? #t #:dialect fhirpath-dialect #:backend 'ir-tree #:step-check fhir-step-problem)
            (verify p #:backend 'ir-closure)
            (verify q #:addressed? #t #:dialect fhirpath-dialect #:backend 'ir-tree #:step-check fhir-step-problem)
            (verify q #:backend 'ir-closure))))

;; outcome : (-> Coll) -> Outcome   (list 'value items), or (list 'error message) — and for an error
;; FHIRPath raised, its kind too (`exn:fp-kind`: 'semantic, 'execution …), which callers read: a
;; back end that raised the right message with the wrong kind differs (fhir/ir/harness's `outcome`
;; compares messages alone)
(define (outcome thunk)
  (with-handlers ([exn:fp? (lambda (e) (list 'error (exn-message e) (exn:fp-kind e)))]
                  [exn:fail? (lambda (e) (list 'error (exn-message e)))])
    (list 'value (thunk))))

;; reference : ast roots externals check -> Outcome   the walker, as eval-fhirpath runs an
;; expression: the static pass (check 'strict or 'lenient) over a single node, then the evaluation
(define (reference ast roots externals check)
  (outcome (lambda ()
             (when (and check (pair? roots) (null? (cdr roots)) (fhir? (car roots)))
               (analyze ast (fhir-type (car roots)) #:strict? (eq? check 'strict)))
             (fp-eval/tree ast roots (make-env roots #:externals externals)))))

;; arms : the evaluators compared, the reference first
;; ir-tree-erased and ir-closure-erased lower with NO root type (every step dynamic): the erasure law,
;; a lowering's types may only cost, never change an answer (translation validation in its
;; differential form)
;; opt-arms: the optimization passes (ir/optimize.rkt), translation validation per pass: every pass
;; on (both back ends, typed, and erased on ir-closure), and each pass alone on ir-closure
(define opt-arms '(ir-tree-opt ir-closure-opt ir-closure-opt-erased
                   ir-closure-opt-types ir-closure-opt-fold ir-closure-opt-scopes ir-closure-opt-fuse
                   ir-closure-opt-hoist ir-tree-opt-hoist ir-closure-opt-empties ir-closure-opt-variants
                   ir-chez-opt ir-chez-opt-erased))
;; chez-arms: ir-chez (ir/chez.rkt, the code generator) directly, through a procedure, erased, and
;; with every subexpression of more than two nodes compiled on its own (`current-split-size` 2:
;; the large-program route, which the material's programs seldom reach at the default)
;; ir-tier: the program's entry under ir.rkt's tier (FHIRPATH_TIER), the closures for one evaluation
;; and its machine code from the second on: three evaluations, which must answer alike
(define chez-arms '(ir-chez ir-chez-procedure ir-chez-erased ir-chez-split ir-tier))
;; tiered: the default — a procedure under the tier with a budget of one visit, asked three times:
;; the walker's answer, then the Core IR's (every pass), each the same
(define arms (append '(tree compiled procedure procedure-again eval-fhirpath tiered
                       ir-tree ir-closure ir-tree-procedure ir-closure-procedure ir-closure-procedure-again ir-closure-sink
                       ir-tree-erased ir-closure-erased)
                     chez-arms opt-arms))

;; opt-arm : Arm -> (values Backend (listof PassName) Typed?) | #f   what an optimization arm runs
(define (opt-arm arm)
  (case arm
    [(ir-tree-opt) (values 'ir-tree all-passes #t)]
    [(ir-closure-opt) (values 'ir-closure all-passes #t)]
    [(ir-closure-opt-erased) (values 'ir-closure all-passes #f)]
    [(ir-closure-opt-types) (values 'ir-closure '(types) #t)]
    [(ir-closure-opt-fold) (values 'ir-closure '(fold) #t)]
    [(ir-closure-opt-scopes) (values 'ir-closure '(scopes) #t)]
    [(ir-closure-opt-fuse) (values 'ir-closure '(fuse) #t)]
    [(ir-closure-opt-hoist) (values 'ir-closure '(hoist) #t)]
    [(ir-tree-opt-hoist) (values 'ir-tree '(hoist) #t)]
    [(ir-closure-opt-empties) (values 'ir-closure '(types empties) #t)]
    [(ir-closure-opt-variants) (values 'ir-closure '(variants) #t)]
    [(ir-chez-opt) (values 'ir-chez all-passes #t)]
    [(ir-chez-opt-erased) (values 'ir-chez all-passes #f)]
    [else (values #f #f #f)]))

;; root-type : Coll -> Symbol | #f   the type the static pass is seeded with
(define (root-type roots) (and (pair? roots) (null? (cdr roots)) (fhir? (car roots)) (fhir-type (car roots))))

;; compare-evaluators : name (listof (list ast roots externals check)) -> void
;; every job by every arm: the walker, the compiled evaluator, a fresh procedure and that
;; procedure a second time (its caches warm), eval-fhirpath, and the IR's back ends directly,
;; through procedures and through the generic back-end route — each lowered program verified
(define procedures (make-hash))
(define (procedure ast check evaluator)
  (hash-ref! procedures (list ast check evaluator) (lambda () (fhirpath-procedure/evaluator ast check evaluator))))

;; run-arm : Arm Job -> Outcome   one job by one arm; a Job is (list ast roots externals check).
;; The IR's arms that are not optimization arms run the programs as lowered (no pass), whatever
;; FHIRPATH_IR_PASSES says
(define (run-arm arm j)
  (if (eq? arm 'tiered) (run-arm* arm j) (parameterize ([current-ir-passes '()]) (run-arm* arm j))))
(define (run-arm* arm j)
  (define ast (car j)) (define roots (cadr j)) (define ext (caddr j)) (define check (cadddr j))
  (define (statically!)
    (when (and check (root-type roots)) (analyze ast (root-type roots) #:strict? (eq? check 'strict))))
  (case arm
    [(tree) (reference ast roots ext check)]
    [(compiled) (outcome (lambda () (statically!) (fp-eval/compiled ast roots (make-env roots #:externals ext))))]
    [(procedure procedure-again) (outcome (lambda () ((procedure ast check 'compiled) roots ext)))]
    [(eval-fhirpath)
     (if check
         (outcome (lambda () (eval-fhirpath ast roots #:externals ext #:strict? (eq? check 'strict))))
         (reference ast roots ext check))]
    [(tiered)
     (define p (hash-ref! procedures (list ast check 'tiered)
                          (lambda () (fhirpath-procedure/evaluator ast check 'tiered #:compile-after 1))))
     (define (once) (outcome (lambda () (p roots ext))))
     (define outcomes (list (once) (once) (once)))
     (if (and (equal? (car outcomes) (cadr outcomes)) (equal? (cadr outcomes) (caddr outcomes)))
         (car outcomes)
         (list 'value (cons 'the-tier-answers-differ outcomes)))]
    [(ir-tree ir-closure ir-chez)
     (outcome (lambda () (statically!) (fp-eval/ir arm ast roots (make-env roots #:externals ext) (root-type roots))))]
    [(ir-chez-erased)
     (outcome (lambda () (statically!) (fp-eval/ir 'ir-chez ast roots (make-env roots #:externals ext) #f)))]
    [(ir-chez-procedure) (outcome (lambda () ((procedure ast check 'ir-chez) roots ext)))]
    [(ir-tier)
     (define d (delay (tiered-direct (lowered ast (root-type roots)) 2)))
     (define (once) (outcome (lambda () (statically!) ((force d) roots (make-env roots #:externals ext)))))
     (define outcomes (list (once) (once) (once)))
     (if (and (equal? (car outcomes) (cadr outcomes)) (equal? (cadr outcomes) (caddr outcomes)))
         (car outcomes)
         (list 'value (cons 'the-tier-answers-differ outcomes)))]
    [(ir-chez-split)
     (outcome (lambda ()
                (statically!)
                (parameterize ([current-split-size 2])
                  (define-values (c _by) (compile-program (lowered ast (root-type roots)) 'ir-chez))
                  ((compiled-direct c) roots (make-env roots #:externals ext)))))]
    [(ir-tree-erased ir-closure-erased)
     (outcome (lambda () (statically!) (fp-eval/ir (if (eq? arm 'ir-tree-erased) 'ir-tree 'ir-closure) ast roots
                                                     (make-env roots #:externals ext) #f)))]
    [(ir-tree-procedure) (outcome (lambda () ((procedure ast check 'ir-tree) roots ext)))]
    [(ir-closure-procedure ir-closure-procedure-again) (outcome (lambda () ((procedure ast check 'ir-closure) roots ext)))]
    [(ir-closure-sink)
     (outcome (lambda ()
                (statically!)
                (define-values (c _by) (compile-program (lowered ast (root-type roots)) 'ir-closure))
                (run-to-list c (cons roots (make-env roots #:externals ext)))))]
    [else
     (define-values (backend passes typed?) (opt-arm arm))
     (outcome (lambda ()
                (statically!)
                (define type (and typed? (root-type roots)))
                (define-values (c _by) (compile-program (lowered/passes ast type passes) backend))
                ((compiled-direct c) roots (make-env roots #:externals ext))))]))

;; compare-evaluators : name (listof (list ast roots externals check)) -> void
;; every job by every arm: the walker, the compiled evaluator, a fresh procedure and that
;; procedure a second time (its caches warm), eval-fhirpath, and the IR's back ends directly,
;; through procedures, lowered with no type (erased) and through the generic back-end route —
;; each lowered program verified
(define (compare-evaluators name jobs #:mostly-values? [mostly-values? #t])
  ;; run : Arm Job Input -> Outcome   a job is its own program; its input is unused here
  (define (run arm j _input) (run-arm arm j))
  (define r (differential (for/list ([j (in-list jobs)]) (ir-case (car j) j #f)) arms #:run run
                          #:verify (lambda (j) (append (verified (car j) (root-type (cadr j))) (verified (car j) #f)))))
  (define bad (report-differences r))
  ;; the erasure arms compare something: how many steps the typed lowerings resolved
  (define-values (fields choices)
    (for/fold ([f 0] [c 0]) ([j (in-list jobs)])
      (define-values (f1 c1) (resolved-steps (lowered (car j) (root-type (cadr j)))))
      (values (+ f f1) (+ c c1))))
  (printf "  evaluator differential, ~a: ~a expressions over their inputs, ~a arms, ~a differ (typed lowerings: ~a field and ~a choice steps resolved)\n"
          name (length jobs) (length arms) (length bad) fields choices)
  (when (pair? bad) (display (report-text r)))
  (check-equal? (length bad) 0 (format "~a: an evaluator differs from the tree walker" name))
  ;; the comparison is not vacuous: most jobs answer values, not errors
  (when mostly-values?
   (check-true (> (count (lambda (j) (eq? 'value (car (reference (car j) (cadr j) (caddr j) (cadddr j))))) (take jobs (min 200 (length jobs))))
                 (quotient (min 200 (length jobs)) 2)))))

;; resolved-steps : Program -> (values Natural Natural)   the step-field and step-choice nodes in it
(define (resolved-steps p)
  (local-require racket/match fhir/ir/ast)
  (let walk ([x p] [f 0] [c 0])
    (cond [(step-field? x) (values (add1 f) c)]
          [(step-choice? x) (values f (add1 c))]
          [(or (struct? x) (pair? x))
           (for/fold ([f f] [c c]) ([y (in-list (if (pair? x) (list (car x) (cdr x)) (cdr (vector->list (struct->vector x)))))])
             (walk y f c))]
          [else (values f c)])))

;; check-needs : name (listof (list ast Node JSON)) -> void
;; needs.rkt's law, by the tree walker and by the program through every optimization pass: an
;; expression with a Need answers no item (and raises nothing) in a resource whose JSON holds none of
;; the Need's keys — the examples as published, and each example that does hold one read again with
;; those keys taken out
(define (check-needs name jobs #:skipped-floor [floor 0])
  (define nothing (list 'value '()))
  ;; the walker's answer, unless it is nothing; then the optimized program's (the law holds of both)
  (define (answers ast node)
    (define r (reference ast (list node) (hash) #f))
    (if (equal? r nothing) (run-arm 'ir-closure-opt (list ast (list node) (hash) #f)) r))
  (define-values (said as-written removed bad)
    (for/fold ([said 0] [as-written 0] [removed 0] [bad '()]) ([j (in-list jobs)])
      (define ast (car j)) (define node (cadr j)) (define json (caddr j))
      (define need (fhirpath-needs ast (fhir-type node)))
      (cond
        [(not need) (values said as-written removed bad)]
        [(not (need-met? need json))
         (define got (answers ast node))
         (values (add1 said) (add1 as-written) removed (if (equal? got nothing) bad (cons (list ast got) bad)))]
        [else
         (define without (for/fold ([h json]) ([k (in-list need)]) (hash-remove h k)))
         (define r (from-json without #:lenient? #t))
         (define got (if (ok? r) (answers ast (ok-value r)) nothing))
         (values (add1 said) as-written (add1 removed) (if (equal? got nothing) bad (cons (list ast got) bad)))])))
  (printf "  needs, ~a: ~a of ~a expressions have a Need; ~a examples hold none of its keys, ~a read again without them; ~a answer something\n"
          name said (length jobs) as-written removed (length bad))
  (for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~s\n      answered ~s\n" (car b) (cadr b)))
  (check-equal? (length bad) 0 (format "~a: an expression answered something without what it needs" name))
  (check-true (>= as-written floor) (format "~a: ~a evaluations decided by their Need, the floor is ~a" name as-written floor)))

;; ---- the types a lowering claims, held to what reaches them ----------------------------------
;; check-step-types : name (listof Job) -> void
;; The erasure arms show that a wrong type costs no answer TODAY (a step-field navigates by name
;; whatever it meets; a step-choice is guarded by the item's own type). An optimizer that trusts a
;; step's type would not be so forgiving, so the claim itself is checked (type soundness, as a
;; run-time property): every typed lowering is run by ir-tree with each step-field and step-choice
;; of type T given a guard first, and every item that reaches the step must be a node of T or of a
;; type built on T. A job that raises says nothing about the items it did not reach.
(define guarded-ops (make-hasheq))      ; T -> the guard's op id, registered once
(define step-violations (make-parameter #f))
;; guard-op : Symbol -> Symbol   a pure, eager op of one operand that records the items not of T
(define (guard-op T)
  (hash-ref! guarded-ops T
             (lambda ()
               (local-require (only-in fhir/ir/catalogue make-op-entry register-op-entry! register-implementation!)
                              (only-in (submod "../types.rkt" unchecked) fhir-ancestors))
               (define id (string->symbol (format "test.typed.~a" T)))
               (register-op-entry! (make-op-entry id #:min 1 #:max 1 #:owner 'fhirpath-tests))
               (register-implementation! 'ir-tree id
                                         (lambda (e coll)
                                           (for ([x (in-list coll)]
                                                 #:unless (and (fhir? x) (memq T (fhir-ancestors (fhir-type x)))))
                                             (define seen (step-violations))
                                             (when seen (set-box! seen (cons (list T (if (fhir? x) (fhir-type x) x)) (unbox seen)))))
                                           coll))
               id)))
;; guarded : Expr (Expr -> Symbol|#f) -> (values Expr Natural)   each typed step's source passed
;; through the guard of its type, and every node ir/types types (the types the passes rely on: the
;; table is the program's own, `program-types`) passed through the guard of that type; with the
;; number of guards
(define (guarded x types)
  (local-require racket/match fhir/ir/ast (only-in fhir/ir/passes map-children))
  (define n 0)
  (define (guard T y) (set! n (add1 n)) (ir-call (guard-op T) (list y) #f))
  (define (g x)
    (define y
      (match x
        [(ir-nav s (and st (step-field _ _ T)) l) (ir-nav (guard T (g s)) st l)]
        [(ir-nav s (and st (step-choice _ T _)) l) (ir-nav (guard T (g s)) st l)]
        [_ (map-children x (lambda (c _role) (g c)))]))
    (define T (types x))
    (if T (guard T y) y))
  (define r (g x))
  (values r n))
(define (check-step-types name jobs)
  (local-require (only-in "../ir/tree.rkt" tree-eval) (only-in "../ir/types.rkt" program-types)
                 (only-in fhir/ir/ast expr-program-expr))
  (for ([passes (list '() all-passes)])
    (define-values (run reached bad)
      (for/fold ([run 0] [reached 0] [bad '()]) ([j (in-list jobs)] #:when (root-type (cadr j)))
        (define ast (car j)) (define roots (cadr j)) (define type (root-type roots))
        (define seen (box '()))
        (define p (optimize (lower-program ast type) type passes))
        (define-values (x guards) (guarded (expr-program-expr p) (program-types p type)))
        (parameterize ([step-violations seen])
          (with-handlers ([exn:fail? void])
            (tree-eval x roots (make-env roots #:externals (caddr j)))))
        (values (add1 run) (+ reached guards)
                (if (null? (unbox seen)) bad (cons (list ast type (remove-duplicates (unbox seen))) bad)))))
    (printf "  step types~a, ~a: ~a typed lowerings run with every resolved step and every typed node guarded (~a guards); ~a let an item of another type reach one\n"
            (if (null? passes) "" " (every pass)") name run reached (length bad))
    (for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~s over ~a: (claimed reached) ~s\n" (car b) (cadr b) (caddr b)))
    (check-equal? (length bad) 0 (format "~a: a lowering claimed a type its items do not have" name))))

;; ---- the effects the passes rely on, held to what programs do ----------------------------------
;; check-effects : name (listof Job) -> void
;; fhir/ir/effects (with FHIRPath's facts, ir/effects.rkt) says of each node whether it may raise and
;; how many items it holds; the passes skip, compute ahead and stop early by it. So the claim itself is
;; checked, as the step types are: every node of each lowering (and of each optimized program) is run
;; by ir-tree inside a guard that records a node said not to raise that raised, or said to hold none,
;; one or at most one item that held more (or, said to hold exactly one, held another number).
(define fx-violations (make-parameter #f))
(define fx-guards (make-hash))                 ; (card . raises?) -> op id
(define (fx-guard card raises?)
  (hash-ref! fx-guards (cons card raises?)
             (lambda ()
               (local-require (only-in fhir/ir/catalogue make-op-entry register-op-entry! register-implementation!))
               (define id (string->symbol (format "test.fx.~a.~a" card (if raises? "raises" "pure"))))
               (register-op-entry! (make-op-entry id #:min 1 #:max 1 #:lazy? #t #:owner 'fhirpath-tests))
               (define (note! what) (define b (fx-violations)) (when b (set-box! b (cons what (unbox b)))))
               (register-implementation!
                'ir-tree id
                (lambda (operands coll e ev)
                  (define v (with-handlers ([exn:fail? (lambda (x) (unless raises? (note! (list 'raised (exn-message x)))) (raise x))])
                              (ev (car operands) coll e)))
                  (when (list? v)
                    (define n (length v))
                    (unless (case card [(none) (= n 0)] [(one) (= n 1)] [(opt) (<= n 1)] [else #t])
                      (note! (list 'card card n))))
                  v))
               id)))
(define (check-effects name jobs)
  (local-require racket/match fhir/ir/ast fhir/ir/effects (only-in fhir/ir/passes map-children)
                 (only-in "../ir/tree.rkt" tree-eval) (only-in "../ir/effects.rkt" fhirpath-program-effects))
  (for ([passes (list '() all-passes)])
    (define-values (run guards bad)
      (for/fold ([run 0] [guards 0] [bad '()]) ([j (in-list jobs)])
        (define ast (car j)) (define roots (cadr j)) (define type (root-type roots))
        (define p (optimize (lower-program ast type) type passes))
        (define table (fhirpath-program-effects p type))
        (define n 0)
        (define (g x)
          (define y (map-children x (lambda (c _r) (g c))))
          (define f (table x))
          (cond [(and f (or (not (fx-raises? f)) (not (eq? (fx-card f) 'many))))
                 (set! n (add1 n))
                 (ir-lazy-call (fx-guard (fx-card f) (fx-raises? f)) (list y) #f)]
                [else y]))
        (define x (g (expr-program-expr p)))
        (define seen (box '()))
        (parameterize ([fx-violations seen])
          (with-handlers ([exn:fail? void])
            (tree-eval x roots (make-env roots #:externals (caddr j)))))
        (values (add1 run) (+ guards n)
                (if (null? (unbox seen)) bad (cons (list ast type (remove-duplicates (unbox seen))) bad)))))
    (printf "  effects~a, ~a: ~a programs run with every node the inference says something of guarded (~a guards); ~a broke a claim\n"
            (if (null? passes) "" " (every pass)") name run guards (length bad))
    (for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~s over ~a: ~s\n" (car b) (cadr b) (caddr b)))
    (check-equal? (length bad) 0 (format "~a: the effect inference said what a program did not do" name))))

;; ---- ternary logic partitioning (fhir/ir/harness `tlp-partition`) ---------------------------
;; check-tlp : name (listof (list ast Node)) (listof ast) -> void
;; for each collection X (an expression over its resource) and each test p: X.where(p),
;; X.where(p.not()) and X.where(p.empty()) hold X's items between them, each once and in X's
;; order — by the walker and by the IR's back ends. Needs no expected answers. A job one of whose
;; four evaluations raises says nothing (and is counted apart).
(define (check-tlp name jobs tests)
  (local-require (only-in "../parser/ast.rkt" fp-call) (only-in fhir/ir/harness tlp-partition))
  (define (where x p) (fp-call x 'where (list p)))
  (define-values (checked raised bad)
    (for*/fold ([checked 0] [raised 0] [bad '()]) ([j (in-list jobs)] [p (in-list tests)] [arm (in-list '(tree ir-tree ir-closure))])
      (define x (car j)) (define roots (list (cadr j)))
      (define (ev ast) (case arm
                         [(tree) (fp-eval/tree ast roots (make-env roots))]
                         [else (fp-eval/ir arm ast roots (make-env roots) (root-type roots))]))
      (define answers
        (with-handlers ([exn:fail? (lambda (_) #f)])
          (list (ev x) (ev (where x p)) (ev (where x (fp-call p 'not '()))) (ev (where x (fp-call p 'empty '()))))))
      (cond [(not answers) (values checked (add1 raised) bad)]
            [(tlp-partition (car answers) (cdr answers))
             => (lambda (why) (values (add1 checked) raised (cons (list arm x p why) bad)))]
            [else (values (add1 checked) raised bad)])))
  (printf "  where's partition, ~a: ~a (collection, test, evaluator) triples hold; ~a raised; ~a do not\n"
          name (- checked (length bad)) raised (length bad))
  (for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~s\n" b))
  (check-equal? (length bad) 0 (format "~a: where(p), where(p.not()), where(p.empty()) do not partition" name)))
