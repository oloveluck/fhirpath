#lang racket/base

;;; bench.rkt — what evaluating FHIRPath costs, for experiments on the evaluator (EXPERIMENTS.md).
;;;
;;; Three workloads over published material (tests/material.rkt), read as FHIR R4, each the way a
;;; consumer of this engine runs it:
;;;   search       every R4 core and US Core SearchParameter over each US Core example of one of its
;;;                base types, a `|` branch at a time, no static pass — what a store does to index
;;;                a resource (fhir-server's index extraction);
;;;   constraints  every constraint of the example's own StructureDefinition, at each element it is
;;;                stated on, with %resource/%rootResource/%context and the lenient static pass —
;;;                what the validator does (fhir-validation's invariants);
;;;   suite        HL7's R4 FHIRPath suite: each expression over its input, strict;
;;;   union-search the multi-base search expressions whole (`Patient.name | Practitioner.name`) over
;;;                each US Core example of a base type, no static pass — a consumer that indexes with
;;;                the published expression as it stands;
;;;   loops        long loops: one Bundle of every US Core example four times (920 entries), with the
;;;                Bundle's own constraints at their elements (what the validator does for a Bundle)
;;;                and loop-expressions-text below (the idioms a program writes over a Bundle: where,
;;;                exists, first, empty, count, all, select, ofType), lenient. The survey's lesson:
;;;                tiny inputs measure fixed costs and hide per-item ones.
;;; BENCH_ONLY=search,loops runs some of them.
;;; Each is run through the entry a consumer holds: `fhirpath-procedure`, the expression made ready
;;; once. FHIRPATH_EXPERIMENT_OFF=PROCEDURE runs them as they were run before it existed (`fp-eval`
;;; over a `make-env`, `eval-fhirpath`), in the same build; FHIRPATH_EVALUATOR=tree is the walker.
;;; The search workload skips a branch the resource cannot answer (needs.rkt), as a store does;
;;; FHIRPATH_EXPERIMENT_OFF=NEEDS runs every branch.
;;; An outcome is a result's length or an error; each round's outcomes are summed into a checksum
;;; and every round must give the first round's, so a change that is fast and wrong fails the run.
;;;
;;;   racket tests/bench.rkt [rounds]        (default 7; the median round and the least are reported)
;;; FHIRPATH_EVALUATOR=ir-closure (or ir-tree, ir-chez) runs them through the Core IR (ir.rkt).
;;; BENCH_COMPILE=1 reports instead what compiling a workload's programs costs: each distinct
;;; (expression, root type) lowered with every pass once, then compiled from fresh nodes (a fasl copy:
;;; the back ends keep a compiled form per node) by ir-closure and by ir-chez, the two alternated.

(require racket/list
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in "../environment.rkt" make-env)
         (only-in fhir/model/node fhir-type fhir?)
         (only-in "../eval.rkt" eval-fhirpath fp-eval fhirpath-procedure fhirpath-procedure/evaluator)
         (only-in "../ir/optimize.rkt" current-ir-passes pass-order)
         (only-in racket/string string-join) racket/promise
         (only-in "../needs.rkt" fhirpath-needs need-met?)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok-value)
         (only-in "../parser/parse.rkt" parse-fhirpath)
         (only-in "../ir.rkt" lowered)
         (only-in "../ir/closure.rkt" closure-compile)
         (only-in "../ir/chez.rkt" chez-compile)
         (only-in fhir/ir/ast expr-program-expr ir-unit-program)
         (only-in fhir/ir/serialize ir->bytes bytes->ir)
         "material.rkt")

;; loop-expressions-text : the expressions the loops workload asks of its Bundle (each over the Bundle)
(define loop-expressions-text
  '("entry.where(resource.id = 'no-such-id').exists()"
    "entry.where(fullUrl.exists()).exists()"
    "entry.resource.ofType(Observation).where(status = 'final').first()"
    "entry.resource.where(meta.profile.exists()).empty()"
    "entry.where(resource is Patient).count()"
    "entry.resource.ofType(Observation).code.coding.where(system = 'http://loinc.org').code.first()"
    "entry.select(resource.id).isDistinct()"
    "entry.all(resource.exists())"
    "entry.resource.ofType(Patient).name.where(use = 'official').family"
    "entry.exists(resource.ofType(Encounter).status = 'finished')"))
(define only (let ([v (getenv "BENCH_ONLY")]) (and v (regexp-split #rx"," v))))

(define core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))
(define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))
(define here (let-values ([(dir _n _d) (split-path (resolved-module-path-name (variable-reference->resolved-module-path (#%variable-reference))))]) dir))
(define procedures? (not (member "PROCEDURE" (regexp-split #rx"," (or (getenv "FHIRPATH_EXPERIMENT_OFF") "")))))

;; outcome : (-> Coll) -> Natural   the result's length; an error counts as 1,000,003
(define-syntax-rule (outcome e) (with-handlers ([exn:fail? (lambda (_) 1000003)]) (length e)))

;; An Arm is (cons Evaluator PassNames): an evaluator of eval.rkt ('compiled 'tree 'ir-tree
;; 'ir-closure) and the optimization passes in force (ir/optimize.rkt). #f: the process's own.
(define current-arm (make-parameter #f))
;; ready : ast check -> procedure   the expression's procedure, one per AST (and arm)
(define procedures (make-hash))
(define (ready ast check)
  (define arm (current-arm))
  (hash-ref! procedures (cons ast arm)
             (lambda () (if arm (fhirpath-procedure/evaluator ast check (car arm)) (fhirpath-procedure ast check)))))

;; current-ir-passes/all : -> (listof PassName)
(define (current-ir-passes/all) (map car pass-order))

;; material : (promise (vector …))   what the workloads are made of, read once
(define material
  (delay
    (let* ([pairs (examples+json us-core)]
           [nodes (map car pairs)])
      (vector pairs nodes
              (for/hasheq ([p (in-list pairs)]) (values (car p) (cdr p)))
              (search-jobs nodes (list core us-core))
              (constraint-jobs nodes core)
              (suite-jobs (build-path here "vendor" "tests-fhir-r4.xml") (build-path here "inputs-r4"))
              (union-search-jobs nodes (list core us-core))
              ;; the Bundle: every example four times, each entry with a fullUrl
              (let ([bundle (ok-value (from-json (hasheq 'resourceType "Bundle" 'type "collection"
                                                         'entry (for*/list ([k (in-range 4)] [p (in-list pairs)])
                                                                  (hasheq 'fullUrl (format "urn:uuid:~a-~a" k (hash-ref (cdr p) 'id "x")) 'resource (cdr p))))
                                                 #:lenient? #t))])
                (cons bundle (constraint-jobs (list bundle) core)))))))

;; workloads : -> (listof (list name evaluations (-> checksum)))
(define (workloads)
  (define m (force material))
  (define pairs (vector-ref m 0))
  (define nodes (vector-ref m 1))
  (define json-of (vector-ref m 2))
  (define search (vector-ref m 3))
  (define rules (vector-ref m 4))
  (define tests (vector-ref m 5))
  ;; a search job as a store holds it: the resource, its JSON, the branch's Need and its procedure
  (define search* (for/list ([j (in-list search)])
                    (vector (list (car j)) (hash-ref json-of (car j))
                            (fhirpath-needs (cdr j) (fhir-type (car j))) (ready (cdr j) #f))))
  (define rules* (for/list ([j (in-list rules)])
                   (define root (list (vector-ref j 0))) (define focus (list (vector-ref j 1)))
                   (vector focus (hash "resource" root "rootResource" root "context" focus) (ready (vector-ref j 2) 'lenient))))
  (define tests* (for/list ([t (in-list tests)]) (cons (cdr t) (ready (car t) 'strict))))
  (define unions (vector-ref m 6))
  (define unions* (for/list ([j (in-list unions)]) (cons (list (car j)) (ready (cdr j) #f))))
  (define bundle (car (vector-ref m 7)))
  (define loops (append (for/list ([j (in-list (cdr (vector-ref m 7)))])
                          (define root (list (vector-ref j 0))) (define focus (list (vector-ref j 1)))
                          (vector focus (hash "resource" root "rootResource" root "context" focus) (ready (vector-ref j 2) 'lenient)))
                        (for/list ([t (in-list loop-expressions-text)])
                          (vector (list bundle) (hash) (ready (parse-fhirpath t) 'lenient)))))
  (filter (lambda (w) (or (not only) (member (car w) only)))
  (list
   (list "search" (length search)
         (if procedures?
             ;; a branch whose Need the resource's JSON does not meet selects nothing: not run
             (lambda () (for/sum ([j (in-list search*)])
                          (if (need-met? (vector-ref j 2) (vector-ref j 1))
                              (outcome ((vector-ref j 3) (vector-ref j 0)))
                              0)))
             (lambda () (for/sum ([j (in-list search)])
                          (define roots (list (car j)))
                          (outcome (fp-eval (cdr j) roots (make-env roots)))))))
   (list "constraints" (length rules)
         (if procedures?
             (lambda () (for/sum ([j (in-list rules*)]) (outcome ((vector-ref j 2) (vector-ref j 0) (vector-ref j 1)))))
             (lambda () (for/sum ([j (in-list rules)])
                          (define root (list (vector-ref j 0)))
                          (define focus (list (vector-ref j 1)))
                          (outcome (eval-fhirpath (vector-ref j 2) focus #:strict? #f
                                                  #:externals (hash "resource" root "rootResource" root "context" focus)))))))
   (list "suite" (length tests)
         (if procedures?
             (lambda () (for/sum ([t (in-list tests*)]) (outcome ((cdr t) (car t)))))
             (lambda () (for/sum ([t (in-list tests)]) (outcome (eval-fhirpath (car t) (cdr t)))))))
   (list "union-search" (length unions)
         (lambda () (for/sum ([j (in-list unions*)]) (outcome ((cdr j) (car j))))))
   (list "loops" (length loops)
         (lambda () (for/sum ([j (in-list loops)]) (outcome ((vector-ref j 2) (vector-ref j 0) (vector-ref j 1)))))))))

;; compile-costs : -> (listof (list name programs closure-ms chez-ms chez-max-ms))   what compiling
;; each workload's distinct programs costs, per program (ms of CPU time outside collection; the
;; least of `tries` alternations)
(define (compile-costs [tries 3])
  (define m (force material))
  (define (type-of root) (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
  (define passes (current-ir-passes/all))
  (define (programs pairs)                              ; pairs : (listof (cons ast roots))
    (remove-duplicates (for/list ([p (in-list pairs)]) (lowered (car p) (type-of (cdr p)) passes)) eq?))
  (define bundle (car (vector-ref m 7)))
  (define groups
    (list (cons "search" (programs (for/list ([j (in-list (vector-ref m 3))]) (cons (cdr j) (list (car j))))))
          (cons "constraints" (programs (for/list ([j (in-list (vector-ref m 4))]) (cons (vector-ref j 2) (list (vector-ref j 1))))))
          (cons "suite" (programs (for/list ([t (in-list (vector-ref m 5))]) (cons (car t) (cdr t)))))
          (cons "union-search" (programs (for/list ([j (in-list (vector-ref m 6))]) (cons (cdr j) (list (car j))))))
          (cons "loops" (programs (append (for/list ([j (in-list (cdr (vector-ref m 7)))]) (cons (vector-ref j 2) (list (vector-ref j 1))))
                                          (for/list ([t (in-list loop-expressions-text)]) (cons (parse-fhirpath t) (list bundle))))))))
  (for/list ([g (in-list groups)] #:when (or (not only) (member (car g) only)))
    (define ps (cdr g))
    ;; total : (Expr -> Compiled) -> (values ms ms)   compiling fresh copies of every program: the
    ;; CPU time of all of them, and the longest one (wall clock: a millisecond is too coarse a CPU clock)
    (define (total compile)
      (define xs (for/list ([p (in-list ps)]) (expr-program-expr (ir-unit-program (bytes->ir (ir->bytes p))))))
      (collect-garbage)
      (define t0 (cpu))
      (define longest (for/fold ([l 0]) ([x (in-list xs)])
                        (define w0 (current-inexact-milliseconds)) (compile x) (max l (- (current-inexact-milliseconds) w0))))
      (values (- (cpu) t0) longest))
    (define-values (cl ch chmax)
      (for/fold ([cl +inf.0] [ch +inf.0] [chmax +inf.0]) ([_ (in-range tries)])
        (define-values (a _a) (total closure-compile))
        (define-values (b longest) (total chez-compile))
        (values (min cl a) (min ch b) (min chmax longest))))
    (list (car g) (length ps) (/ cl (max 1 (length ps))) (/ ch (max 1 (length ps))) chmax)))

;; a round runs a workload `passes` times and reports one pass (a pass is a few milliseconds: too
;; short to time alone on a machine with neighbours)
(define passes 20)
;; cpu : -> milliseconds   this process's CPU time outside garbage collection: what the work
;; costs, not how long a machine with neighbours took to get to it (wall time varied by a third
;; between two runs of one build)
(define (cpu) (- (current-process-milliseconds) (current-gc-milliseconds)))

(module+ main
  (define rounds (let ([a (current-command-line-arguments)]) (if (pair? (vector->list a)) (string->number (vector-ref a 0)) 7)))
  ;; time : Workload -> (values Checksum (listof ms))   `rounds` rounds of `passes` passes each
  (define (time w)
    (define run (caddr w))
    (define first-sum (run))                      ; the first round reads the lazy nodes
    (values first-sum
            (for/list ([_ (in-range rounds)])
              (collect-garbage)
              (define t0 (cpu))
              (define sum (for/last ([_ (in-range passes)]) (run)))
              (define t (/ (- (cpu) t0) (exact->inexact passes)))
              (unless (= sum first-sum) (error 'bench "~a: a round answered ~a, the first ~a" (car w) sum first-sum))
              t)))
  (define (us ms w) (real->decimal-string (/ (* 1000 ms) (max 1 (cadr w))) 3))
  (cond
    [(not (and core us-core)) (printf "bench: fhir-spec is not installed\n")]
    [(getenv "BENCH_COMPILE")
     (for ([r (in-list (compile-costs))])
       (printf "~a: ~a programs; compiling one: ir-closure ~a ms, ir-chez ~a ms (the longest ~a ms)\n"
               (list-ref r 0) (list-ref r 1) (real->decimal-string (list-ref r 2) 3)
               (real->decimal-string (list-ref r 3) 3) (real->decimal-string (list-ref r 4) 1))
       (flush-output))]
    [(getenv "BENCH_ARMS")
     ;; BENCH_ARMS=compiled:none,ir-closure:all,ir-closure:fold … — the arms in one process, alternated
     ;; BENCH_ALTERNATIONS times (default 5): each workload, then each arm in turn `rounds` rounds, so a
     ;; drift of the machine falls on every arm alike. Reported per arm: the least of every round, and
     ;; the least of each alternation.
     (define arms (for/list ([a (in-list (regexp-split #rx"," (getenv "BENCH_ARMS")))])
                    (define parts (regexp-split #rx":" a))
                    (cons (string->symbol (car parts))
                          (if (equal? (cadr parts) "all") (current-ir-passes/all)
                              (if (equal? (cadr parts) "none") '() (map string->symbol (regexp-split #rx"[+]" (cadr parts))))))))
     (define alternations (let ([v (getenv "BENCH_ALTERNATIONS")]) (or (and v (string->number v)) 5)))
     (define per-arm (for/list ([arm (in-list arms)])
                       (parameterize ([current-arm arm] [current-ir-passes (cdr arm)]) (workloads))))
     (for ([k (in-range (length (car per-arm)))])
       (define name (car (list-ref (car per-arm) k)))
       (define leasts (make-hash))                  ; arm -> (listof least ms), one per alternation
       (define sums (make-hash))
       (for* ([_ (in-range alternations)] [(arm ws) (in-parallel (in-list arms) (in-list per-arm))])
         (define w (list-ref ws k))
         (define-values (sum times) (parameterize ([current-ir-passes (cdr arm)]) (time w)))
         (hash-set! sums arm sum)
         (hash-update! leasts arm (lambda (l) (cons (apply min times) l)) '()))
       (for ([arm (in-list arms)] [ws (in-list per-arm)])
         (define w (list-ref ws k))
         (define ls (reverse (hash-ref leasts arm)))
         (printf "~a ~a:~a: ~a evaluations; least ~a µs each; per alternation ~a (checksum ~a)\n"
                 name (car arm) (if (null? (cdr arm)) "none" (string-join (map symbol->string (cdr arm)) "+"))
                 (cadr w) (us (apply min ls) w) (string-join (for/list ([l ls]) (us l w)) " ") (hash-ref sums arm)))
       (flush-output))]
    [else
     (for ([w (in-list (workloads))])
       (define-values (first-sum times) (time w))
       (define median (list-ref (sort times <) (quotient rounds 2)))
       (define least (apply min times))
       (printf "~a: ~a evaluations, median ~a ms, ~a µs each; least ~a µs each (checksum ~a)\n"
               (car w) (cadr w) (real->decimal-string median 1)
               (real->decimal-string (/ (* 1000 median) (max 1 (cadr w))) 2)
               (real->decimal-string (/ (* 1000 least) (max 1 (cadr w))) 3) first-sum))]))
