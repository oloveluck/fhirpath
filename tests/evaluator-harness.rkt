#lang racket/base

;;; evaluator-harness.rkt — every evaluator against the tree walker, result by result.
;;;
;;; The tree walker (`fp-eval/tree`) is the reference; the compiled evaluator (`fp-eval/compiled`),
;;; the procedure a consumer holds (`fhirpath-procedure`), and the Core IR's two back ends (ir.rkt:
;;; ir-tree and ir-closure, directly, through a procedure, and through fhir/ir/backend's generic
;;; route with a sink) must give the SAME outcome everywhere: the same items (equal?) or the same
;;; error (its message). An Outcome is (list 'value items) or (list 'error message). The arms are
;;; run by fhir/ir/harness's `differential`, which also verifies (fhir/ir/check) the program each
;;; job lowers to. The caller has required the FHIR version's types.

(require rackunit racket/list
         (only-in fhir/model/node fhir? fhir-type)
         (only-in "../analyze.rkt" analyze)
         (only-in "../environment.rkt" make-env)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value)
         (only-in "../needs.rkt" fhirpath-needs need-met?)
         (only-in "../eval.rkt" fp-eval/tree fp-eval/compiled fp-eval/ir fhirpath-procedure/evaluator eval-fhirpath)
         (only-in "../ir.rkt" lowered)
         (only-in fhir/ir/harness differential ir-case report-differences report-text)
         (only-in "../error.rkt" exn:fp? exn:fp-kind)
         (only-in fhir/ir/backend compile-program run-to-list)
         (only-in fhir/ir/check verify)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in "../ir/lower.rkt" lower-program)
         (only-in "../ir/catalogue.rkt" fhirpath-dialect))

(provide compare-evaluators check-needs check-tlp check-step-types arms verified run-arm root-type)

;; verified : ast Symbol|#f -> (listof Problem)   the program an expression lowers to for a focus of
;; this type, held to everything the verifier can ask: addressed, FHIRPath's dialect (the truth rule,
;; the fail op's literals), every operation implemented for both back ends, every step held to the
;; type it names. (`lowered` refuses a program that does not verify; this says why, as data.)
(define (verified ast type)
  (with-handlers ([exn:fail? (lambda (e) (list (exn-message e)))])
    (define p (lower-program ast type))
    (append (verify p #:addressed? #t #:dialect fhirpath-dialect #:backend 'ir-tree #:step-check fhir-step-problem)
            (verify p #:backend 'ir-closure))))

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
(define arms '(tree compiled procedure procedure-again eval-fhirpath
               ir-tree ir-closure ir-tree-procedure ir-closure-procedure ir-closure-procedure-again ir-closure-sink
               ir-tree-erased ir-closure-erased))

;; root-type : Coll -> Symbol | #f   the type the static pass is seeded with
(define (root-type roots) (and (pair? roots) (null? (cdr roots)) (fhir? (car roots)) (fhir-type (car roots))))

;; compare-evaluators : name (listof (list ast roots externals check)) -> void
;; every job by every arm: the walker, the compiled evaluator, a fresh procedure and that
;; procedure a second time (its caches warm), eval-fhirpath, and the IR's back ends directly,
;; through procedures and through the generic back-end route — each lowered program verified
(define procedures (make-hash))
(define (procedure ast check evaluator)
  (hash-ref! procedures (list ast check evaluator) (lambda () (fhirpath-procedure/evaluator ast check evaluator))))

;; run-arm : Arm Job -> Outcome   one job by one arm; a Job is (list ast roots externals check)
(define (run-arm arm j)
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
    [(ir-tree ir-closure)
     (outcome (lambda () (statically!) (fp-eval/ir arm ast roots (make-env roots #:externals ext) (root-type roots))))]
    [(ir-tree-erased ir-closure-erased)
     (outcome (lambda () (statically!) (fp-eval/ir (if (eq? arm 'ir-tree-erased) 'ir-tree 'ir-closure) ast roots
                                                     (make-env roots #:externals ext) #f)))]
    [(ir-tree-procedure) (outcome (lambda () ((procedure ast check 'ir-tree) roots ext)))]
    [(ir-closure-procedure ir-closure-procedure-again) (outcome (lambda () ((procedure ast check 'ir-closure) roots ext)))]
    [(ir-closure-sink)
     (outcome (lambda ()
                (statically!)
                (define-values (c _by) (compile-program (lowered ast (root-type roots)) 'ir-closure))
                (run-to-list c (cons roots (make-env roots #:externals ext)))))]))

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
;; needs.rkt's law, by the tree walker: an expression with a Need answers no item (and raises
;; nothing) in a resource whose JSON holds none of the Need's keys — the examples as published,
;; and each example that does hold one read again with those keys taken out
(define (check-needs name jobs #:skipped-floor [floor 0])
  (define nothing (list 'value '()))
  (define (answers ast node) (reference ast (list node) (hash) #f))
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
;; guarded : Expr -> Expr   each typed step's source passed through the guard of its type
(define (guarded x)
  (local-require racket/match fhir/ir/ast)
  (define (g y) (guarded y))
  (match x
    [(ir-nav s (and st (step-field _ _ T)) l) (ir-nav (ir-call (guard-op T) (list (g s)) l) st l)]
    [(ir-nav s (and st (step-choice _ T _)) l) (ir-nav (ir-call (guard-op T) (list (g s)) l) st l)]
    [(ir-nav s st l) (ir-nav (g s) st l)]
    [(ir-let bs b l) (ir-let (for/list ([b (in-list bs)]) (list (car b) (g (cadr b)))) (g b) l)]
    [(ir-call op os l) (ir-call op (map g os) l)]
    [(ir-lazy-call op os l) (ir-lazy-call op (map g os) l)]
    [(ir-if c t f l) (ir-if (g c) (g t) (g f) l)]
    [(ir-each k s v b l) (ir-each k (g s) v (g b) l)]
    [(ir-sort s ks l) (ir-sort (g s) (for/list ([k (in-list ks)]) (cons (g (car k)) (cdr k))) l)]
    [(ir-aggregate s v b i l) (ir-aggregate (g s) v (g b) (and i (g i)) l)]
    [(ir-new t fs l) (ir-new t (for/list ([f (in-list fs)]) (cons (car f) (g (cdr f)))) l)]
    [_ x]))
(define (check-step-types name jobs)
  (local-require (only-in "../ir/tree.rkt" tree-eval) (only-in fhir/ir/ast expr-program-expr))
  (define-values (run reached bad)
    (for/fold ([run 0] [reached 0] [bad '()]) ([j (in-list jobs)] #:when (root-type (cadr j)))
      (define ast (car j)) (define roots (cadr j))
      (define seen (box '()))
      (define p (lower-program ast (root-type roots)))
      (parameterize ([step-violations seen])
        (with-handlers ([exn:fail? void])
          (tree-eval (guarded (expr-program-expr p)) roots (make-env roots #:externals (caddr j)))))
      (define-values (f1 c1) (resolved-steps p))
      (values (add1 run) (+ reached f1 c1)
              (if (null? (unbox seen)) bad (cons (list ast (root-type roots) (remove-duplicates (unbox seen))) bad)))))
  (printf "  step types, ~a: ~a typed lowerings run with every resolved step guarded (~a steps); ~a let an item of another type reach a step\n"
          name run reached (length bad))
  (for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~s over ~a: (claimed reached) ~s\n" (car b) (cadr b) (caddr b)))
  (check-equal? (length bad) 0 (format "~a: a lowering claimed a type its items do not have" name)))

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
