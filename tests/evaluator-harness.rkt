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
         (only-in fhir/ir/harness differential ir-case report-differences report-text outcome)
         (only-in fhir/ir/backend compile-program run-to-list)
         (only-in fhir/ir/check verify))

(provide compare-evaluators check-needs check-tlp arms)

;; reference : ast roots externals check -> Outcome   the walker, as eval-fhirpath runs an
;; expression: the static pass (check 'strict or 'lenient) over a single node, then the evaluation
(define (reference ast roots externals check)
  (outcome (lambda ()
             (when (and check (pair? roots) (null? (cdr roots)) (fhir? (car roots)))
               (analyze ast (fhir-type (car roots)) #:strict? (eq? check 'strict)))
             (fp-eval/tree ast roots (make-env roots #:externals externals)))))

;; arms : the evaluators compared, the reference first
(define arms '(tree compiled procedure procedure-again eval-fhirpath
               ir-tree ir-closure ir-tree-procedure ir-closure-procedure ir-closure-procedure-again ir-closure-sink))

;; root-type : Coll -> Symbol | #f   the type the static pass is seeded with
(define (root-type roots) (and (pair? roots) (null? (cdr roots)) (fhir? (car roots)) (fhir-type (car roots))))

;; compare-evaluators : name (listof (list ast roots externals check)) -> void
;; every job by every arm: the walker, the compiled evaluator, a fresh procedure and that
;; procedure a second time (its caches warm), eval-fhirpath, and the IR's back ends directly,
;; through procedures and through the generic back-end route — each lowered program verified
(define (compare-evaluators name jobs #:mostly-values? [mostly-values? #t])
  (define procedures (make-hash))
  (define (procedure ast check evaluator)
    (hash-ref! procedures (list ast check evaluator) (lambda () (fhirpath-procedure/evaluator ast check evaluator))))
  ;; run : Arm Job Input -> Outcome   a job is its own program; its input is unused here
  (define (run arm j _input)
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
      [(ir-tree-procedure) (outcome (lambda () ((procedure ast check 'ir-tree) roots ext)))]
      [(ir-closure-procedure ir-closure-procedure-again) (outcome (lambda () ((procedure ast check 'ir-closure) roots ext)))]
      [(ir-closure-sink)
       (outcome (lambda ()
                  (statically!)
                  (define-values (c _by) (compile-program (lowered ast (root-type roots)) 'ir-closure))
                  (run-to-list c (cons roots (make-env roots #:externals ext)))))]))
  (define r (differential (for/list ([j (in-list jobs)]) (ir-case (car j) j #f)) arms #:run run
                          #:verify (lambda (j) (verify (lowered (car j) (root-type (cadr j))) #:addressed? #t))))
  (define bad (report-differences r))
  (printf "  evaluator differential, ~a: ~a expressions over their inputs, ~a arms, ~a differ\n" name (length jobs) (length arms) (length bad))
  (when (pair? bad) (display (report-text r)))
  (check-equal? (length bad) 0 (format "~a: an evaluator differs from the tree walker" name))
  ;; the comparison is not vacuous: most jobs answer values, not errors
  (when mostly-values?
   (check-true (> (count (lambda (j) (eq? 'value (car (reference (car j) (cadr j) (caddr j) (cadddr j))))) (take jobs (min 200 (length jobs))))
                 (quotient (min 200 (length jobs)) 2)))))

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
