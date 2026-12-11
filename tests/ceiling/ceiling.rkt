#lang racket/base

;;; ceiling.rkt — how fast could the best code a generator writes be? (EXPERIMENTS.md, "The
;;; ceiling of generated code"). Not run by `raco test` (info.rkt omits tests/ceiling).
;;;
;;;   racket tests/ceiling/ceiling.rkt check      every hand version held to the walker
;;;   racket tests/ceiling/ceiling.rkt [rounds]   the timing (default 25 rounds, 5 alternations)
;;;
;;; The jobs are tests/bench.rkt's, read the same way (tests/material.rkt over US Core's examples,
;;; the loops' Bundle of every example four times): each case (hand.rkt) over the jobs of its
;;; workload whose expression is the case's. The arms: `closure` — the expression's procedure as
;;; a consumer holds it (`fhirpath-procedure`, ir-closure with every pass, the default evaluator);
;;; `a`, `b` — the hand versions; `d` — the raw JSON (where written). Groups: `closure` runs each
;;; branch's procedure (a search branch only when its Need is met, as a store does), `c` the group.
;;;
;;; CHECK: every arm's outcome on every job is the walker's (fp-eval/tree: the same items, or the
;;; same error message and kind); and its READS: on a copy of each job's resource with an unknown
;;; key added to every JSON object, read leniently afresh for each arm, the node's record of what
;;; its read left out (`node-drops #:read-only? #t`: one entry for every object whose node a
;;; program read, and every invalid value it read) is the default evaluator's (ir-closure with
;;; every pass, whose fused loops stop early and so read less than the walker). A `d` version is counted where
;;; it differs, not refused (it is not the same semantics). Timing: CPU time outside collection,
;;; every arm of a case alternated in one process, the least round.

(require racket/list racket/promise racket/string
         (only-in fhir/r4/schemas)
         (only-in fhir/spec-package spec-package-path)
         (only-in fhir/model/node fhir? fhir-type)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/serialize/to-json node->jsexpr)
         (only-in fhir/serialize/lenient node-drops)
         (only-in fhir/result/result ok-value)
         (only-in fhirpath/eval fp-eval/tree fhirpath-procedure/evaluator)
         (only-in fhirpath/environment make-env)
         (only-in fhirpath/analyze analyze)
         (only-in fhirpath/error exn:fp? exn:fp-kind)
         (only-in fhirpath/print fhirpath->string)
         (only-in fhirpath/parser/parse parse-fhirpath)
         (only-in fhirpath/needs fhirpath-needs need-met?)
         (only-in fhirpath/ir/optimize current-ir-passes pass-order)
         (only-in fhirpath/ir lowered program-direct)
         (only-in (submod fhirpath/environment unchecked) env)
         "../material.rkt" "hand.rkt")

;; ---- the material, as bench.rkt reads it --------------------------------------------------------
(define core (spec-package-path "hl7.fhir.r4.core.tgz" #:optional? #t))
(define us-core (spec-package-path "hl7.fhir.us.core.tgz" #:optional? #t))
(define here (let-values ([(dir _n _d) (split-path (resolved-module-path-name (variable-reference->resolved-module-path (#%variable-reference))))]) dir))

;; A Job is (job ast root ext json check): an expression over a focus collection with its externals,
;; the JSON of the resource it was read from (#f when the focus is not a resource of the material),
;; the static check the workload runs ('lenient, or #f)
(struct job (ast root ext json check))

(define material
  (delay
    (let* ([pairs (examples+json us-core)]
           [nodes (map car pairs)]
           [json-of (for/hasheq ([p (in-list pairs)]) (values (car p) (cdr p)))]
           [bundle-json (hasheq 'resourceType "Bundle" 'type "collection"
                                'entry (for*/list ([k (in-range 4)] [p (in-list pairs)])
                                         (hasheq 'fullUrl (format "urn:uuid:~a-~a" k (hash-ref (cdr p) 'id "x")) 'resource (cdr p))))]
           [bundle (ok-value (from-json bundle-json #:lenient? #t))])
      (hasheq 'pairs pairs 'json-of json-of
              'search (search-jobs nodes (list core us-core))
              'constraints (constraint-jobs nodes core)
              'union-search (union-search-jobs nodes (list core us-core))
              'bundle bundle 'bundle-json bundle-json
              'bundle-constraints (constraint-jobs (list bundle) core)))))

;; resource-ext : Node Node -> Externals   what the validator gives a constraint
(define (constraint-ext root focus)
  (let ([r (list root)] [f (list focus)]) (hash "resource" r "rootResource" r "context" f)))

;; jobs-of : Symbol String -> (listof Job)   a workload's jobs whose expression is the text
(define (jobs-of workload text [type #f])
  (define m (force material))
  (define json-of (hash-ref m 'json-of))
  (define (same? ast) (equal? (fhirpath->string ast) text))
  (case workload
    [(search union-search)
     (for/list ([j (in-list (hash-ref m workload))] #:when (same? (cdr j))
                #:when (or (not type) (eq? (fhir-type (car j)) type))
                #:when (need-met? (fhirpath-needs (cdr j) (fhir-type (car j))) (hash-ref json-of (car j))))
       (job (cdr j) (list (car j)) (hash) (hash-ref json-of (car j)) #f))]
    [(constraints)
     (for/list ([j (in-list (hash-ref m 'constraints))] #:when (same? (vector-ref j 2)))
       (define root (vector-ref j 0)) (define focus (vector-ref j 1))
       (job (vector-ref j 2) (list focus) (constraint-ext root focus)
            (if (eq? root focus) (hash-ref json-of root) #f) 'lenient))]
    [(loops)
     (define bundle (hash-ref m 'bundle))
     (define from-rules (for/list ([j (in-list (hash-ref m 'bundle-constraints))] #:when (same? (vector-ref j 2))) j))
     (if (pair? from-rules)
         (for/list ([j (in-list from-rules)])
           (job (vector-ref j 2) (list (vector-ref j 1)) (constraint-ext (vector-ref j 0) (vector-ref j 1))
                (and (eq? (vector-ref j 0) (vector-ref j 1)) (hash-ref m 'bundle-json)) 'lenient))
         (list (job (parse-fhirpath text) (list bundle) (hash) (hash-ref m 'bundle-json) 'lenient)))]))

;; ---- outcomes ---------------------------------------------------------------------------------
;; An Outcome is (list 'value Coll) | (list 'error String Symbol|#f)
(define (outcome thunk)
  (with-handlers ([exn:fail? (lambda (x) (list 'error (exn-message x) (and (exn:fp? x) (exn:fp-kind x))))])
    (list 'value (thunk))))
;; walker : Job -> Outcome   the reference: the static check the workload runs, then the walker
(define (walker j)
  (outcome (lambda ()
             (define root (job-root j))
             (when (and (job-check j) (pair? root) (null? (cdr root)) (fhir? (car root)))
               (analyze (job-ast j) (fhir-type (car root)) #:strict? #f))
             (fp-eval/tree (job-ast j) root (make-env root #:externals (job-ext j))))))
;; closure-arm : Job -> (Coll Externals -> Coll)   the procedure a consumer holds (ir-closure, every pass)
(define procedures (make-hash))
(define (closure-arm j)
  (hash-ref! procedures (cons (job-ast j) (job-check j))
             (lambda () (parameterize ([current-ir-passes (map car pass-order)])
                          (fhirpath-procedure/evaluator (job-ast j) (job-check j) 'ir-closure)))))

;; direct-arm : Job -> (Coll Externals -> Coll)   ir-closure's compiled program, an environment made
;; per call (no procedure around it)
(define (direct-arm j)
  (define root (job-root j))
  (define type (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
  (define d (program-direct 'ir-closure (lowered (job-ast j) type (map car pass-order))))
  (lambda (root ext) (d root (env root 0 '() (box (hash)) ext root))))

;; native-arm : Job -> (Coll Externals -> Coll)   the same program as ir-chez writes it (ir/chez.rkt:
;; machine code for the loops, steps and tests; the closures for the rest), an environment made per call
(define (native-arm j)
  (define root (job-root j))
  (define type (and (pair? root) (null? (cdr root)) (fhir? (car root)) (fhir-type (car root))))
  (define d (program-direct 'ir-chez (lowered (job-ast j) type (map car pass-order))))
  (lambda (root ext) (d root (env root 0 '() (box (hash)) ext root))))

;; ---- reads ------------------------------------------------------------------------------------
;; damaged : JSON -> JSON   an unknown key in every object
(define (damaged x)
  (cond [(hash? x) (for/fold ([h (hash-set x 'zzzUnknown 0)]) ([(k v) (in-hash x)]) (hash-set h k (damaged v)))]
        [(list? x) (map damaged x)]
        [else x]))
;; reads : JSON (Node Externals -> Any) Boolean -> (listof Drop)   a fresh lenient read of the
;; damaged resource, the arm run over it (as the job's root and %resource), what its read recorded
(define (reads json run)
  (define n (ok-value (from-json (damaged json) #:lenient? #t)))
  (with-handlers ([exn:fail? void]) (run n))
  (sort (node-drops n #:read-only? #t) string<? #:key car))

;; ---- the check ---------------------------------------------------------------------------------
(define (take-at-most l n) (take l (min n (length l))))
;; check-case : Case -> (values Natural Natural Natural (listof String))   jobs checked, reads checked,
;; jobs on which the raw JSON version differs, problems
(define (check-case c)
  (define jobs (jobs-of (ceiling-case-workload c) (ceiling-case-text c) (ceiling-case-type c)))
  (define raw (hash-ref raw-versions (ceiling-case-name c) #f))
  (define problems '())
  (define (problem! fmt . xs) (set! problems (cons (apply format fmt xs) problems)))
  (define reads-checked 0)
  (define raw-differ 0)
  (for ([j (in-list jobs)] [k (in-naturals)])
    (define want (walker j))
    (define got-closure (outcome (lambda () ((closure-arm j) (job-root j) (job-ext j)))))
    (unless (equal? got-closure want) (problem! "~a job ~a: closure ~s, walker ~s" (ceiling-case-name c) k got-closure want))
    (for ([s (in-list (ceiling-case-steps c))])
      (define got (outcome (lambda () ((cdr s) (job-root j) (job-ext j)))))
      (unless (equal? got want) (problem! "~a job ~a: step ~a ~s, walker ~s" (ceiling-case-name c) k (car s) got want)))
    (when (and raw (job-json j))
      (unless (equal? (outcome (lambda () (raw (job-json j)))) want) (set! raw-differ (add1 raw-differ))))
    ;; reads: only where the focus is the resource the JSON is of
    (when (job-json j)
      (set! reads-checked (add1 reads-checked))
      (define (run-with arm) (lambda (n) (let ([root (list n)])
                                            (arm root (if (hash-has-key? (job-ext j) "resource")
                                                          (hash "resource" root "rootResource" root "context" root)
                                                          (job-ext j))))))
      ;; the reads are the default evaluator's (ir-closure with every pass: fuse's early exits read
      ;; less than the walker, by the owner's decision), every arm held to them
      (define want-reads (reads (job-json j) (run-with (closure-arm j))))
      (for ([s (in-list (ceiling-case-steps c))])
        (define got-reads (reads (job-json j) (run-with (cdr s))))
        (unless (equal? got-reads want-reads)
          (problem! "~a job ~a: step ~a read differently: ~s more, ~s fewer than ir-closure" (ceiling-case-name c) k (car s)
                    (take-at-most (remove* want-reads got-reads) 5) (take-at-most (remove* got-reads want-reads) 5))))))
  (values (length jobs) reads-checked raw-differ (reverse problems)))

;; group-jobs : Group -> (listof (cons Node (listof Job)))   each Observation with its branches' jobs
(define (group-jobs g)
  (define m (force material))
  (define json-of (hash-ref m 'json-of))
  (define asts (map parse-fhirpath (group-texts g)))
  (for/list ([p (in-list (hash-ref m 'pairs))] #:when (eq? (fhir-type (car p)) 'Observation))
    (define n (car p))
    (cons n (for/list ([a (in-list asts)])
              (case (group-workload g)
                [(search) (job a (list n) (hash) (cdr p) #f)]
                [else (job a (list n) (constraint-ext n n) (cdr p) 'lenient)])))))
;; group-closure : Group -> (Node -> (vectorof Coll))   each branch's procedure (a search branch only
;; when its Need is met)
(define (group-closure g)
  (define asts (map parse-fhirpath (group-texts g)))
  (define search? (eq? (group-workload g) 'search))
  (define procs (for/list ([a (in-list asts)]) (closure-arm (job a #f #f #f (if search? #f 'lenient)))))
  (define needs (for/list ([a (in-list asts)]) (fhirpath-needs a 'Observation)))
  (define json-of (hash-ref (force material) 'json-of))
  (lambda (n)
    (define root (list n))
    (define ext (if search? (hash) (constraint-ext n n)))
    (define json (hash-ref json-of n #f))
    (for/vector #:length (length procs) ([p (in-list procs)] [need (in-list needs)])
      (if (and search? json (not (need-met? need json))) '() (p root ext)))))
;; group-hand : Group -> (Node -> (vectorof Coll))
(define (group-hand g)
  (define asts (map parse-fhirpath (group-texts g)))
  (define fallback (for/vector ([a (in-list asts)]) (closure-arm (job a #f #f #f 'lenient))))
  (define proc ((group-proc g) fallback))
  (define search? (eq? (group-workload g) 'search))
  (lambda (n) (proc (list n) (if search? (hash) (constraint-ext n n)))))

(define (check-group g)
  (define problems '())
  (define hand (group-hand g))
  (define clos (group-closure g))
  (define slots (length (group-texts g)))
  (for ([nj (in-list (group-jobs g))] [k (in-naturals)])
    (define n (car nj))
    (define got (outcome (lambda () (hand n))))
    (define got-closure (outcome (lambda () (clos n))))
    (for ([j (in-list (cdr nj))] [i (in-naturals)])
      (define want (walker j))
      (define (slot o) (if (eq? (car o) 'value) (list 'value (vector-ref (cadr o) i)) o))
      (unless (equal? (slot got) want) (set! problems (cons (format "~a resource ~a branch ~a: ~s, walker ~s" (group-name g) k i (slot got) want) problems)))
      (unless (equal? (slot got-closure) want) (set! problems (cons (format "~a resource ~a branch ~a: closure ~s, walker ~s" (group-name g) k i (slot got-closure) want) problems)))))
  ;; reads: the group's against the closures', each on a fresh read of the damaged resource
  (define json-of (hash-ref (force material) 'json-of))
  (for ([nj (in-list (group-jobs g))] [k (in-naturals)])
    (define json (hash-ref json-of (car nj)))
    (define want (reads json (lambda (n) (clos n))))
    (define got (reads json (lambda (n) (hand n))))
    (unless (equal? got want)
      (set! problems (cons (format "~a resource ~a: the group read ~s more, ~s fewer" (group-name g) k
                                   (take-at-most (remove* want got) 5) (take-at-most (remove* got want) 5))
                           problems))))
  (values (length (group-jobs g)) slots (reverse problems)))

;; ---- timing -----------------------------------------------------------------------------------
(define (cpu) (- (current-process-milliseconds) (current-gc-milliseconds)))
(define (length-or-error thunk) (with-handlers ([exn:fail? (lambda (_) 1000003)]) (thunk)))
;; least-rounds : (listof (cons name (-> Any))) Natural Natural Natural -> (listof (cons name ms))
;; each arm's least round (a round is `passes` runs), the arms alternated `alternations` times
(define (least-rounds arms rounds alternations passes)
  (define least (make-hash))
  (for* ([_ (in-range alternations)] [a (in-list arms)])
    ((cdr a))                                     ; a warm run
    (for ([_ (in-range (max 1 (quotient rounds alternations)))])
      (collect-garbage 'minor)
      (define t0 (cpu))
      (for ([_ (in-range passes)]) ((cdr a)))
      (define t (/ (- (cpu) t0) (exact->inexact passes)))
      (hash-update! least (car a) (lambda (l) (min l t)) +inf.0)))
  (for/list ([a (in-list arms)]) (cons (car a) (hash-ref least (car a)))))

;; cold-thunks : (listof Job) (Job -> (Coll Externals -> Coll)) -> (listof (-> Coll))   each run
;; reads its resource afresh from its JSON (leniently: a lazy node) and runs the arm over it
(define (cold-thunks jobs proc-of)
  (for/list ([j (in-list jobs)])
    (define json (job-json j)) (define p (proc-of j))
    (define constraint? (hash-has-key? (job-ext j) "resource"))
    (lambda ()
      (define root (list (ok-value (from-json json #:lenient? #t))))
      (p root (if constraint? (hash "resource" root "rootResource" root "context" root) (job-ext j))))))

;; passes-for : (-> Any) -> Natural   runs a round, so that a round is about 100 ms (timed on the
;; first arm, warm)
(define (passes-for run)
  (run)
  (define t0 (current-inexact-milliseconds))
  (for ([_ (in-range 3)]) (run))
  (define each (/ (- (current-inexact-milliseconds) t0) 3))
  (max 1 (inexact->exact (round (/ 100.0 (max 0.001 each))))))

(define (time-case c rounds alternations)
  (define jobs (jobs-of (ceiling-case-workload c) (ceiling-case-text c) (ceiling-case-type c)))
  ;; every arm a list of thunks made ahead, one a job: each arm pays the same call per job
  ;; thunks : (Job -> (Coll Externals -> Coll)) -> (listof (-> Coll))
  (define (thunks proc-of) (for/list ([j (in-list jobs)]) (let ([root (job-root j)] [ext (job-ext j)] [p (proc-of j)]) (lambda () (p root ext)))))
  (define (run-arm ts) (lambda () (for/sum ([t (in-list ts)]) (length-or-error (lambda () (length (t)))))))
  (define raw (hash-ref raw-versions (ceiling-case-name c) #f))
  (define arms
    (append (list (cons 'closure (run-arm (thunks closure-arm)))
                  ;; the same program's closure called directly with an environment made per call:
                  ;; what the procedure's entry (its static check, its cache of the root's type) costs
                  (cons 'direct (run-arm (thunks direct-arm)))
                  (cons 'native (run-arm (thunks native-arm))))
            (for/list ([s (in-list (ceiling-case-steps c))])
              (cons (car s) (run-arm (thunks (lambda (j) (cdr s))))))
            (if (and raw (andmap job-json jobs))
                (list (cons 'd (run-arm (for/list ([j (in-list jobs)]) (let ([json (job-json j)]) (lambda () (raw json))))))
                      ;; COLD: a fresh lenient read of the resource each run (as a store's index
                      ;; extraction meets it), then the closure, or b — beside d, which makes no node
                      (cons 'read (run-arm (cold-thunks jobs (lambda (j) (lambda (root ext) '())))))
                      (cons 'closure-cold (run-arm (cold-thunks jobs closure-arm)))
                      (cons 'b-cold (run-arm (cold-thunks jobs (lambda (j) (cdr (assq 'b (ceiling-case-steps c))))))))
                '())))
  (values (length jobs) (least-rounds arms rounds alternations (passes-for (cdar arms)))))

(define (time-group g rounds alternations)
  (define nodes (map car (group-jobs g)))
  (define clos (group-closure g)) (define hand (group-hand g))
  (define (run f) (lambda () (for/sum ([n (in-list nodes)]) (length-or-error (lambda () (vector-length (f n)))))))
  (values (length nodes) (least-rounds (list (cons 'closure (run clos)) (cons 'c (run hand))) rounds alternations
                                        (passes-for (run clos)))))

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (cond
    [(not (and core us-core)) (printf "ceiling: fhir-spec is not installed\n")]
    [(member "check" args)
     (define total-problems
       (for/sum ([c (in-list cases)])
         (define-values (n r raw-differ problems) (check-case c))
         (printf "~a: ~a jobs, every arm the walker's ~a; reads checked on ~a~a\n"
                 (ceiling-case-name c) n (if (null? problems) "(0 differ)" (format "EXCEPT ~a" (length problems))) r
                 (if (hash-ref raw-versions (ceiling-case-name c) #f) (format "; raw JSON (d) differs on ~a" raw-differ) ""))
         (for ([p (in-list (take problems (min 5 (length problems))))]) (printf "   ~a\n" p))
         (length problems)))
     ;; what the raw JSON (d) costs in semantics: a value the lenient read drops is still a key
     (let* ([json (hasheq 'resourceType "Observation" 'status "final" 'code (hasheq 'text "x")
                          'dataAbsentReason "not a CodeableConcept" 'valueString "x")]
            [n (ok-value (from-json json #:lenient? #t))]
            [j (job (parse-fhirpath "dataAbsentReason.empty() or value.empty()") (list n) (constraint-ext n n) json 'lenient)])
       (printf "raw JSON on an Observation whose dataAbsentReason is a text: the walker ~s, c1's d ~s\n"
               (walker j) ((hash-ref raw-versions 'c1-or-empty) json)))
     (define group-problems
       (for/sum ([g (in-list groups)])
         (define-values (n slots problems) (check-group g))
         (printf "~a: ~a resources x ~a branches, the group and the closures the walker's, the group's reads the closures' ~a\n" (group-name g) n slots
                 (if (null? problems) "(0 differ)" (format "EXCEPT ~a" (length problems))))
         (for ([p (in-list (take problems (min 5 (length problems))))]) (printf "   ~a\n" p))
         (length problems)))
     (exit (if (zero? (+ total-problems group-problems)) 0 1))]
    [else
     (define rounds (or (and (pair? args) (string->number (car args))) 25))
     (define alternations 5)
     (define only (let ([v (getenv "CEILING_ONLY")]) (and v (map string->symbol (string-split v ",")))))
     (for ([c (in-list cases)] #:when (or (not only) (memq (ceiling-case-name c) only)))
       (define-values (n times) (time-case c rounds alternations))
       (define base (cdr (assq 'closure times)))
       (printf "~a (~a evaluations): ~a\n" (ceiling-case-name c) n
               (string-join (for/list ([t (in-list times)])
                              (format "~a ~a µs (~ax)" (car t) (real->decimal-string (/ (* 1000 (cdr t)) (max 1 n)) 3)
                                      (real->decimal-string (/ base (max 1e-9 (cdr t))) 2)))
                            ", "))
       (flush-output))
     (for ([g (in-list groups)] #:when (or (not only) (memq (group-name g) only)))
       (define-values (n times) (time-group g rounds alternations))
       (define base (cdr (assq 'closure times)))
       (printf "~a (~a resources): ~a\n" (group-name g) n
               (string-join (for/list ([t (in-list times)])
                              (format "~a ~a µs a resource (~ax)" (car t) (real->decimal-string (/ (* 1000 (cdr t)) (max 1 n)) 3)
                                      (real->decimal-string (/ base (max 1e-9 (cdr t))) 2)))
                            ", "))
       (flush-output))]))
