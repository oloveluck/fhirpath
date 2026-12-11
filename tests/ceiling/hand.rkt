#lang racket/base

;;; hand.rkt — the code an ideal generator could write, by hand, for a dozen expressions of
;;; tests/bench.rkt's workloads (the ceiling measurement; ceiling.rkt times and checks it).
;;;
;;; Each Case is (ceiling-case name why text root-type workload steps): an expression, why it was chosen, and
;;; its hand-written versions, each a Hand : (Coll Externals -> Coll) — the same entry a consumer's
;;; procedure takes (the focus collection; the externals as a hash of name -> Coll) — in
;;; increasing steps:
;;;   a  push-based fusion: one loop over the input, no intermediate lists, every operation still
;;;      the catalogue's own procedure (generic: lists in, lists out) and every step still
;;;      navigate.rkt's navigator;
;;;   b  plus type and cardinality specialization: a field read by its key from a node the types
;;;      prove (`fhir-ref`), a single value unwrapped, a primitive compared with string=? or eq?,
;;;      an environment made only when an operation needs one; a generic call where the types do
;;;      not prove the shape;
;;;   g  (the two loop cases) what a loop generator would WRITE: the closure back end's unboxed
;;;      forms pasted where their closures were called, nothing else changed — the measurement
;;;      taken before ir/chez.rkt was rewritten to write exactly this;
;;;   d  (measure only) the raw JSON read for known keys instead of the lazy node: a predicate
;;;      over the keys' presence. NOT the same semantics: a lenient read drops a value that is not
;;;      valid FHIR, which the JSON still holds; ceiling.rkt counts where it differs.
;;; and two Groups (c): every search branch of Observation in one function walking the resource
;;; once, and every root constraint of Observation in one function (shared prefixes read once).
;;;
;;; EXACT SEMANTICS, the rules every hand version keeps (ceiling.rkt holds them to the walker):
;;;   - the same answer, or the same error (message and kind) at the same point;
;;;   - the same reads of the lazy nodes (every field the program reads is read, also where the
;;;     answer is already known, so a node's record of what its read left out — the unread notes
;;;     sql-on-fhir reports — is the same): a choice element reads all its members; a loop that
;;;     builds its source whole reads every item's field;
;;;   - a short circuit only where the program has one (`or`, `implies` is eager, `exists` tests
;;;     every item, `any`/`find` stop), or where nothing after it can raise or read.

(require racket/list
         (only-in (submod fhir/model/node unchecked) fhir-ref)
         (only-in fhir/model/node fhir? fhir-type)
         (only-in fhir/ir/input input-protocol-step)
         fhir/ir/ast
         (only-in fhirpath/ir/input fhir-node-protocol)
         (only-in fhirpath/ir/catalogue implementation-of)
         (only-in (submod fhirpath/navigate unchecked) navigator navigator/item field-values no-field listify)
         (only-in (submod fhirpath/environment unchecked) env env-lookup-external)
         (only-in (submod fhirpath/functions unchecked) proj-env)
         (only-in (submod fhirpath/equality unchecked) member=? distinct=)
         (only-in (submod fhirpath/value unchecked) item->system)
         (only-in (submod fhirpath/types unchecked) item-of-type? item-of-type-tester)
         (only-in fhir/model/base primitive-type?)
         (only-in (submod fhirpath/operators unchecked) apply-binop)
         (only-in (submod fhirpath/regex unchecked) regex-matches?)
         (only-in fhirpath/runtime eval-typeop)
         (submod fhirpath/error unchecked))

(provide (struct-out ceiling-case) (struct-out group) cases groups)

;; A Case is (ceiling-case Symbol String String Symbol|#f Symbol (listof (cons Symbol Hand)))
;;   name, why it was chosen, the expression's text, the type its procedure is lowered for, the
;;   workload its jobs come from ('search 'constraints 'loops), the hand versions by step.
(struct ceiling-case (name why text type workload steps))
;; A Group is (group Symbol String (listof String) Symbol (Coll Externals -> (vectorof Coll|Exn)))
;;   name, why, the expressions it answers (in order), the workload, the hand-written group
;;   (each slot the branch's answer, or the exception it raises).
(struct group (name why texts workload proc))

;; ---- what every version uses ------------------------------------------------------------------
(define (impl id) (implementation-of id))
(define is-true (impl 'fp.is-true))
(define op-is (impl 'fp.op.is))
(define op-eq (impl 'fp.op.=))
(define op-or (impl 'fp.op.or))
(define op-implies (impl 'fp.op.implies))
(define op-gt (impl 'fp.op.>))
(define f-resolve (impl 'fp.resolve))
(define f-empty (impl 'fp.empty))
(define f-exists (impl 'fp.exists))
(define f-count (impl 'fp.count))
(define f-not (impl 'fp.not))
(define f-intersect (impl 'fp.intersect))
(define f-matches (impl 'fp.matches))
(define f-of-type (impl 'fp.ofType))
(define (run-operand c coll e) (c coll e))

;; root-env : Coll Externals -> Env   the environment a procedure makes for its root
(define (root-env root ext) (env root 0 '() (box (hash)) ext root))
;; fr : Node Symbol -> Value | no-field   one field of a node the types prove
(define (fr n k) (fhir-ref n k no-field))
;; external : Externals String -> Coll   %name, or the error the program raises
(define (external ext name)
  (or (hash-ref ext name #f) (fp-error 'semantic (format "unknown environment variable %~a" name))))
;; choice-step : Symbol Symbol (listof Symbol) -> (Coll -> Coll)   the closure back end's own step
(define (choice-step name type keys) ((input-protocol-step fhir-node-protocol) (step-choice name type keys)))
;; members : Node (listof Symbol) -> Coll   a choice element's values, every member read in order
(define (members n keys)
  (for/fold ([acc '()] #:result (reverse acc)) ([k (in-list keys)])
    (define v (fr n k))
    (if (eq? v no-field) acc (append (reverse (listify v)) acc))))
;; absent? : Node (listof Symbol) -> Boolean   no member holds a value; every member read
(define (all-absent? n keys)
  (for/fold ([none? #t]) ([k (in-list keys)]) (and (eq? (fr n k) no-field) none?)))

(define obs-value-keys '(valueQuantity valueCodeableConcept valueString valueBoolean valueInteger valueRange
                         valueRatio valueSampledData valueTime valueDateTime valuePeriod))
(define effective-keys '(effectiveDateTime effectivePeriod effectiveTiming effectiveInstant))

;; ---- S1 Observation.code (a token) -------------------------------------------------------------
(define nav-code (navigator 'code))
(define s1-a (lambda (root ext) (nav-code root)))
(define s1-b (lambda (root ext) (field-values (car root) 'code)))

;; ---- S2 Observation.subject.where(resolve() is Patient) (a reference) --------------------------
(define nav-subject (navigator 'subject))
(define (s2-a root ext)
  (define e (root-env root ext))
  (for/list ([x (in-list (nav-subject root))] [i (in-naturals)]
             #:when (is-true #f (op-is #f (f-resolve (proj-env e x i) (list x)) '(Patient))))
    x))
;; resolve() reads the environment's root alone (a contained resource, a Bundle's entry), so the
;; item's own environment is not made; the environment is made only when there is a subject
(define (s2-b root ext)
  (define v (fr (car root) 'subject))
  (cond [(eq? v no-field) '()]
        [else (define e (root-env root ext))
              (for/list ([x (in-list (listify v))]
                         #:when (equal? (eval-typeop 'is (f-resolve e (list x)) 'Patient) '(#t)))
                x)]))

;; ---- S3 Observation.effective (a date: a choice) -----------------------------------------------
(define eff-step (choice-step 'effective 'Observation effective-keys))
(define (s3-a root ext) (eff-step root))
(define (s3-b root ext) (members (car root) effective-keys))

;; ---- S4 Observation.component.value as Quantity (a choice in a loop, a type) -------------------
(define nav-component (navigator 'component))
(define comp-value-step (choice-step 'value 'ObservationComponent obs-value-keys))
;; a: one loop over the components, each value pushed through `as` as it is found
(define (s4-a root ext)
  (for*/list ([c (in-list (nav-component root))]
              [v (in-list (comp-value-step (list c)))]
              #:when (pair? (eval-typeop 'as (list v) 'Quantity)))
    v))
;; b: the members read (all of them: the reads), valueQuantity's kept: of an ObservationComponent's
;; value[x] only valueQuantity's type is Quantity or built on it
(define (s4-b root ext)
  (define cs (fr (car root) 'component))
  (if (eq? cs no-field)
      '()
      (for*/list ([c (in-list (listify cs))]
                  [v (in-list (let ([q (fr c 'valueQuantity)])
                                (for ([k (in-list (cdr obs-value-keys))]) (fr c k))
                                (if (eq? q no-field) '() (listify q))))])
        v)))

;; ---- S5 the multi-base Patient search expression whole (a union of 30 branches) ---------------
;; after the types pass every branch but Observation's is a filter over nothing: the union is
;; S2's answer made distinct
(define (s5-b root ext) (let ([r (s2-b root ext)]) (if (or (null? r) (null? (cdr r))) r (distinct= r))))
(define (s5-a root ext) (distinct= (s2-a root ext)))

;; ---- C1 obs-6: dataAbsentReason.empty() or value.empty() ---------------------------------------
(define nav-dar (navigator 'dataAbsentReason))
(define obs-value-step (choice-step 'value 'Observation obs-value-keys))
(define (c1-a root ext)
  (define l (f-empty #f (nav-dar root)))
  (if (equal? l '(#t)) l (apply-binop 'or l (f-empty #f (obs-value-step root)))))
(define (c1-b root ext)
  (define n (car root))
  (if (eq? (fr n 'dataAbsentReason) no-field) '(#t) (list (all-absent? n obs-value-keys))))
;; d: the JSON's keys (a value the lenient read dropped is still a key here)
(define (c1-d json) (if (hash-has-key? json 'dataAbsentReason) (list (for/and ([k (in-list obs-value-keys)]) (not (hash-has-key? json k)))) '(#t)))

;; ---- C2 obs-7: value.empty() or component.code.where(coding.intersect(%resource.code.coding)
;;      .exists()).empty() (a where/exists, an external) -----------------------------------------
(define nav-coding (navigator 'coding))
(define nav-code* (navigator 'code))
;; a: the codes pushed through the test one by one (every item tested: exists), no list of codes
(define (c2-a root ext)
  (define l (f-empty #f (obs-value-step root)))
  (cond
    [(equal? l '(#t)) l]
    [else
     (define e (root-env root ext))
     (define found?
       (for*/fold ([any? #f]) ([c (in-list (nav-component root))] [x (in-list (nav-code* (list c)))])
         (define t (is-true #f (f-exists (list (lambda (_c _e) (f-intersect #f (nav-coding (list x))
                                                                              (nav-coding (nav-code* (external ext "resource"))))))
                                         (list x) e run-operand)))
         (or t any?)))
     (apply-binop 'or l (f-not #f (list found?)))]))
;; b: %resource.code.coding computed when first needed (an unbound %resource raises at the first
;; code, as it does there) and kept; a code's test is "one of its codings is = to one of those".
;; Every code and every coding is still read (the source is built whole and every item tested
;; there); the comparisons stop once one code holds (nothing in them can raise or read)
(define (c2-b root ext)
  (define n (car root))
  (cond
    [(all-absent? n obs-value-keys) '(#t)]
    [else
     (define resource-codings #f)
     (define (codings)
       (or resource-codings
           (let ([r (nav-coding (nav-code* (external ext "resource")))]) (set! resource-codings r) r)))
     (define cs (fr n 'component))
     (define found?
       (for*/fold ([found? #f]) ([c (in-list (if (eq? cs no-field) '() (listify cs)))]
                                 [x (in-list (let ([v (fr c 'code)]) (if (eq? v no-field) '() (listify v))))])
         (define own (fr x 'coding))
         (define theirs (codings))
         (or found?
             (and (not (eq? own no-field))
                  (for/or ([y (in-list (listify own))]) (member=? y theirs))))))
     (list (not found?))]))

;; ---- C3 (enableWhen.count() > 2) implies enableBehavior.exists() (implies; at an item) --------
(define nav-enable-when (navigator 'enableWhen))
(define nav-enable-behavior (navigator 'enableBehavior))
(define (c3-a root ext)
  (op-implies #f (op-gt #f (f-count #f (nav-enable-when root)) '(2))
              (f-exists (list (lambda (c e) (nav-enable-behavior c))) root #f run-operand)))
;; implies is eager: both sides read, then the Boolean table
(define (c3-b root ext)
  (define n (car root))
  (define count (let ([v (fr n 'enableWhen)]) (if (eq? v no-field) 0 (length (listify v)))))
  (define behaviour? (not (eq? (fr n 'enableBehavior) no-field)))
  (if (> count 2) (list behaviour?) '(#t)))
(define (c3-d json) (if (> (length (hash-ref json 'enableWhen '())) 2) (list (hash-has-key? json 'enableBehavior)) '(#t)))

;; ---- C4 name.matches('[A-Z]([A-Za-z0-9_]){0,254}') (a regular expression) ----------------------
(define nav-name (navigator 'name))
(define c4-pattern "[A-Z]([A-Za-z0-9_]){0,254}")
(define (c4-a root ext) (f-matches #f (nav-name root) (list c4-pattern)))
;; b: the name's String read from the primitive; several or no String are matches()'s own errors
(define (c4-b root ext)
  (define v (fr (car root) 'name))
  (cond [(eq? v no-field) '()]
        [(and (not (list? v)) (string? (item->system v))) (list (regex-matches? (item->system v) c4-pattern))]
        [else (f-matches #f (listify v) (list c4-pattern))]))

;; ---- C5 bdl-3 entry.all(request.exists() = (%resource.type = 'batch' or … 'transaction' or
;;      'history')) over the 920-entry Bundle (all; an external in every item) --------------------
(define nav-entry (navigator 'entry))
(define nav-request (navigator 'request))
(define nav-type (navigator 'type))
(define (c5-right ext)
  (define (is t) (op-eq #f (nav-type (external ext "resource")) (list t)))
  (define l1 (is "batch"))
  (define l2 (if (equal? l1 '(#t)) l1 (apply-binop 'or l1 (is "transaction"))))
  (if (equal? l2 '(#t)) l2 (apply-binop 'or l2 (is "history"))))
(define (c5-a root ext)
  (list (for/and ([x (in-list (nav-entry root))])
          (is-true #f (op-eq #f (f-exists (list (lambda (c e) (nav-request c))) (list x) #f run-operand) (c5-right ext))))))
;; b: the right side holds in no item ($this does not occur in it): computed at the first item (its
;; error is raised there, as it is there) and kept; each item compares a Boolean
(define (c5-b root ext)
  (define es (fr (car root) 'entry))
  (define right #f)
  (list (or (eq? es no-field)
            (for/and ([x (in-list (listify es))])
              (define left (not (eq? (fr x 'request) no-field)))
              (unless right (set! right (c5-right ext)))
              (cond [(equal? right '(#t)) left]
                    [(equal? right '(#f)) (not left)]
                    [else (is-true #f (op-eq #f (list left) right))])))))

;; ---- L1 entry.resource.ofType(Observation).where(status = 'final').first() (find) -------------
(define nav-resource (navigator 'resource))
(define nav-status (navigator 'status))
;; a: every entry's resource read (the source is built whole there), each Observation tested until
;; one holds, no intermediate list
(define (l1-a root ext)
  (define found #f)
  (for* ([en (in-list (nav-entry root))] [r (in-list (nav-resource (list en)))])
    (when (and (not found) (pair? (f-of-type #f (list r) '(Observation)))
               (is-true #f (op-eq #f (nav-status (list r)) '("final"))))
      (set! found r)))
  (if found (list found) '()))
;; b: no resource type is built on Observation, so ofType is the type's name; status is a code
(define (l1-b root ext)
  (define es (fr (car root) 'entry))
  (define found #f)
  (unless (eq? es no-field)
    (for ([en (in-list (listify es))])
      (define r (fr en 'resource))                ; read whatever is found: the source is whole there
      (when (and (not found) (not (eq? r no-field)) (fhir? r) (eq? (fhir-type r) 'Observation))
        (define s (fr r 'status))
        (when (and (not (eq? s no-field)) (equal? (item->system s) "final")) (set! found r)))))
  (if found (list found) '()))

;; ---- L2 entry.exists(resource.ofType(Encounter).status = 'finished') (any) -------------------
(define (l2-a root ext)
  (list (for/or ([en (in-list (nav-entry root))])
          (is-true #f (op-eq #f (nav-status (f-of-type #f (nav-resource (list en)) '(Encounter))) '("finished"))))))
(define (l2-b root ext)
  (define es (fr (car root) 'entry))
  (list (and (not (eq? es no-field))
             (for/or ([en (in-list (listify es))])
               (define r (fr en 'resource))
               (and (not (eq? r no-field)) (fhir? r) (eq? (fhir-type r) 'Encounter)
                    (let ([s (fr r 'status)]) (and (not (eq? s no-field)) (equal? (item->system s) "finished"))))))))

;; ---- g: what a loop generator would WRITE (the plan's K, measured before it is built) ----------
;; The closure back end's unboxed forms pasted in place, no closure between them: a value is a Coll
;; or one item (an R); a field step reads the node's field in line and calls the step's own
;; procedure only when the node does not hold it; a type test is the tester's call; `= 'text'`
;; compares a text in line and hands any other shape to the implementation. Mechanical: every
;; form below is one clause of ir/closure.rkt's unboxed mode, written where its closure was called.
(define st-entry (navigator/item 'entry))
(define st-resource (navigator/item 'resource))
(define st-status (navigator/item 'status))
(define observation? (item-of-type-tester 'Observation))
(define encounter? (item-of-type-tester 'Encounter))
(define none (string->uninterned-symbol "none"))
(define-syntax-rule (g-step st key x)             ; the step of one item
  (let ([it x])
    (if (fhir? it)
        (let ([held (fhir-ref it 'key no-field)]) (if (eq? held no-field) (st it) held))
        (st it))))
(define-syntax-rule (g-nav st key r)               ; the step of an R
  (let ([v r])
    (cond [(pair? v) (if (null? (cdr v)) (g-step st key (car v)) (append-map (lambda (x) (listify (g-step st key x))) v))]
          [(null? v) '()]
          [else (g-step st key v)])))
(define-syntax-rule (g-each r x body)              ; body for each item of an R
  (let ([v r])
    (cond [(pair? v) (let loop ([l v]) (when (pair? l) (let ([x (car l)]) body) (loop (cdr l))))]
          [(null? v) (void)]
          [else (let ([x v]) body)])))
(define-syntax-rule (g-single r)
  (let ([v r]) (cond [(pair? v) (if (null? (cdr v)) (car v) none)] [(null? v) none] [else v])))
(define-syntax-rule (g-text x)                     ; a text's System value, else none
  (let ([v x]) (cond [(string? v) v] [(eq? v none) none] [(primitive-type? v) (let ([s (item->system v)]) (if (string? s) s none))] [else none])))
(define-syntax-rule (g-coll r) (let ([v r]) (if (or (pair? v) (null? v)) v (list v))))
(define-syntax-rule (g-true? e r)                  ; the truth of an R or a Truth
  (let ([v r]) (cond [(eq? v #t) #t] [(eq? v #f) #f] [(null? v) #f] [else (is-true e (g-coll v))])))
(define-syntax-rule (g-=text e r text lit)         ; r = 'text', is it true
  (let* ([v r] [t (g-text (g-single v))])
    (cond [(string? t) (string=? t text)] [(null? v) #f] [else (g-true? e (op-eq e (g-coll v) lit))])))
(define lit-final '("final"))
(define lit-finished '("finished"))
(define (l1-g root ext)
  (define e (root-env root ext))
  (define found #f)
  (g-each (g-nav st-entry entry root) en
    (g-each (g-step st-resource resource en) r
      (when (observation? r)
        (unless found
          (when (g-=text e (g-step st-status status r) "final" lit-final) (set! found (list r)))))))
  (or found '()))
(define (l2-g root ext)
  (define e (root-env root ext))
  (define s (g-nav st-entry entry root))
  (define-syntax-rule (test en)
    (let* ([r1 (g-step st-resource resource en)]
           [r2 (cond [(pair? r1) (filter encounter? r1)] [(null? r1) '()] [(encounter? r1) r1] [else '()])])
      (g-=text e (g-nav st-status status r2) "finished" lit-finished)))
  (list (cond [(pair? s) (let loop ([l s]) (and (pair? l) (or (test (car l)) (loop (cdr l)))))]
              [(null? s) #f]
              [else (test s)])))

(define cases
  (list
   (ceiling-case 's1-token "a token: one field of the resource, the commonest shape of a search parameter"
     "Observation.code" 'Observation 'search `((a . ,s1-a) (b . ,s1-b)))
   (ceiling-case 's2-reference "a reference: a filter whose test calls resolve() and a type test"
     "Observation.subject.where(resolve() is Patient)" 'Observation 'search `((a . ,s2-a) (b . ,s2-b)))
   (ceiling-case 's3-date "a date: a choice element, every member read"
     "Observation.effective" 'Observation 'search `((a . ,s3-a) (b . ,s3-b)))
   (ceiling-case 's4-quantity "a choice inside a loop, then a type (value as Quantity over the components)"
     "Observation.component.value as Quantity" 'Observation 'search `((a . ,s4-a) (b . ,s4-b)))
   (ceiling-case 's5-union "a multi-base expression whole: 30 branches of which the types pass leaves one"
     "((((((((((((((((((((((((((((((AllergyIntolerance.patient | CarePlan.subject.where(resolve() is Patient)) | CareTeam.subject.where(resolve() is Patient)) | ClinicalImpression.subject.where(resolve() is Patient)) | Composition.subject.where(resolve() is Patient)) | Condition.subject.where(resolve() is Patient)) | Consent.patient) | DetectedIssue.patient) | DeviceRequest.subject.where(resolve() is Patient)) | DeviceUseStatement.subject) | DiagnosticReport.subject.where(resolve() is Patient)) | DocumentManifest.subject.where(resolve() is Patient)) | DocumentReference.subject.where(resolve() is Patient)) | Encounter.subject.where(resolve() is Patient)) | EpisodeOfCare.patient) | FamilyMemberHistory.patient) | Flag.subject.where(resolve() is Patient)) | Goal.subject.where(resolve() is Patient)) | ImagingStudy.subject.where(resolve() is Patient)) | Immunization.patient) | List.subject.where(resolve() is Patient)) | MedicationAdministration.subject.where(resolve() is Patient)) | MedicationDispense.subject.where(resolve() is Patient)) | MedicationRequest.subject.where(resolve() is Patient)) | MedicationStatement.subject.where(resolve() is Patient)) | NutritionOrder.patient) | Observation.subject.where(resolve() is Patient)) | Procedure.subject.where(resolve() is Patient)) | RiskAssessment.subject.where(resolve() is Patient)) | ServiceRequest.subject.where(resolve() is Patient)) | SupplyDelivery.patient) | VisionPrescription.patient"
     'Observation 'union-search `((a . ,s5-a) (b . ,s5-b)))
   (ceiling-case 'c1-or-empty "obs-6: two empty() under a short-circuiting or, a choice element"
     "dataAbsentReason.empty() or value.empty()" 'Observation 'constraints `((a . ,c1-a) (b . ,c1-b)))
   (ceiling-case 'c2-where-exists "obs-7: a where(…).exists() over a nested path, intersect, an external"
     "value.empty() or component.code.where(coding.intersect(%resource.code.coding).exists()).empty()" 'Observation 'constraints
     `((a . ,c2-a) (b . ,c2-b)))
   (ceiling-case 'c3-implies "que-12: implies (eager), count() and a comparison, at a backbone element"
     "(enableWhen.count() > 2) implies enableBehavior.exists()" #f 'constraints `((a . ,c3-a) (b . ,c3-b)))
   (ceiling-case 'c4-matches "a regular expression over a primitive (FHIR's cnl-0 style name rule)"
     "name.matches('[A-Z]([A-Za-z0-9_]){0,254}')" #f 'constraints `((a . ,c4-a) (b . ,c4-b)))
   (ceiling-case 'c5-all "bdl-3: all() over the 920 entries of the loops' Bundle, an external in every test"
     "entry.all(request.exists() = (((%resource.type = 'batch') or (%resource.type = 'transaction')) or (%resource.type = 'history')))"
     'Bundle 'loops `((a . ,c5-a) (b . ,c5-b)))
   (ceiling-case 'l1-find "where(…).first() over a long list (the fuse pass's find)"
     "entry.resource.ofType(Observation).where(status = 'final').first()" 'Bundle 'loops `((a . ,l1-a) (b . ,l1-b) (g . ,l1-g)))
   (ceiling-case 'l2-any "exists(…) over a long list (the fuse pass's any)"
     "entry.exists(resource.ofType(Encounter).status = 'finished')" 'Bundle 'loops `((a . ,l2-a) (b . ,l2-b) (g . ,l2-g)))))

;; raw : the step-d versions, by case name (JSON -> Coll)
(provide raw-versions)
;; c5-d : the Bundle's JSON: each entry's `request` key against its type's text
(define (c5-d json)
  (define right (and (member (hash-ref json 'type #f) '("batch" "transaction" "history")) #t))
  (list (for/and ([en (in-list (hash-ref json 'entry '()))]) (eq? (hash-has-key? en 'request) right))))
;; l2-d : an entry whose resource's resourceType and status are the texts
(define (l2-d json)
  (list (for/or ([en (in-list (hash-ref json 'entry '()))])
          (define r (hash-ref en 'resource #f))
          (and (hash? r) (equal? (hash-ref r 'resourceType #f) "Encounter") (equal? (hash-ref r 'status #f) "finished")))))

(define raw-versions (hasheq 'c1-or-empty c1-d 'c3-implies c3-d 'c5-all c5-d 'l2-any l2-d))

;; ---- the groups (c) ---------------------------------------------------------------------------
;; G1: every search branch of an Observation (the search workload's 37), the resource walked once:
;; each field read once into a local, each branch's answer made from the locals. A branch the
;; types do not settle (extension('…'), resolve()) calls the catalogue's procedure.
(define f-extension (impl 'fp.extension))
(define (once n k) (let ([v (fr n k)]) (if (eq? v no-field) '() (listify v))))
(define observation-branches
  '("Observation" "Observation.component" "Observation.code" "Observation.component.dataAbsentReason"
    "Observation.component.code" "Observation.component.value as Quantity" "Observation.status"
    "Observation.subject.where(resolve() is Patient)"
    "Observation.extension('http://hl7.org/fhir/StructureDefinition/observation-geneticsDnaVariant')"
    "Observation.component.value as CodeableConcept" "Observation.effective" "Observation.category"
    "Observation.value as SampledData" "Observation.dataAbsentReason"
    "Observation.extension('http://hl7.org/fhir/StructureDefinition/observation-geneticsAminoAcidChangeName')"
    "Observation.value as CodeableConcept" "Observation.component.value as SampledData" "Observation.value as Quantity"
    "Observation.focus" "Observation.device" "Observation.identifier" "Observation.hasMember" "Observation.value as string"
    "Observation.performer" "Resource.meta.lastUpdated" "Observation.value as Period" "Observation.partOf"
    "Observation.encounter" "Observation.method" "Observation.basedOn" "Observation.specimen"
    "Observation.extension('http://hl7.org/fhir/StructureDefinition/observation-geneticsGene')"
    "Observation.value as dateTime" "(Observation.value as CodeableConcept).text" "Observation.derivedFrom"
    "Observation.subject"))
;; typed : Coll Symbol -> Coll   `as T` of values whose types the schema gives (one member each)
(define (member-of n key) (let ([v (fr n key)]) (if (eq? v no-field) '() (listify v))))
(define (observation-group root ext)
  (define n (car root))
  (define (ext-of url) (f-extension #f root (list url)))
  ;; the value members, read once (all of them, as a choice step does)
  (define vals (for/list ([k (in-list obs-value-keys)]) (cons k (member-of n k))))
  (define (val k) (cdr (assq k vals)))
  (define comps (once n 'component))
  (define comp-vals (for/list ([c (in-list comps)]) (for/list ([k (in-list obs-value-keys)]) (cons k (member-of c k)))))
  (define (comp-val k) (append* (for/list ([cv (in-list comp-vals)]) (cdr (assq k cv)))))
  (define subject (once n 'subject))
  (define vcc (val 'valueCodeableConcept))
  (vector
   (list n) comps (once n 'code) (append* (for/list ([c (in-list comps)]) (once c 'dataAbsentReason)))
   (append* (for/list ([c (in-list comps)]) (once c 'code))) (comp-val 'valueQuantity) (once n 'status)
   (if (null? subject) '()
       (let ([e (root-env root ext)])
         (for/list ([x (in-list subject)] #:when (equal? (eval-typeop 'is (f-resolve e (list x)) 'Patient) '(#t))) x)))
   (ext-of "http://hl7.org/fhir/StructureDefinition/observation-geneticsDnaVariant")
   (comp-val 'valueCodeableConcept) (members n effective-keys) (once n 'category)
   (val 'valueSampledData) (once n 'dataAbsentReason)
   (ext-of "http://hl7.org/fhir/StructureDefinition/observation-geneticsAminoAcidChangeName")
   vcc (comp-val 'valueSampledData) (val 'valueQuantity)
   (once n 'focus) (once n 'device) (once n 'identifier) (once n 'hasMember) (val 'valueString)
   (once n 'performer) (let ([m (once n 'meta)]) (append* (for/list ([x (in-list m)]) (once x 'lastUpdated))))
   (val 'valuePeriod) (once n 'partOf) (once n 'encounter) (once n 'method) (once n 'basedOn) (once n 'specimen)
   (ext-of "http://hl7.org/fhir/StructureDefinition/observation-geneticsGene")
   (val 'valueDateTime) (append* (for/list ([c (in-list vcc)]) (once c 'text))) (once n 'derivedFrom) subject))

;; G2: every root constraint of an Observation (the constraints workload's 7, in its order). Five
;; read `contained` first; an Observation with none answers them at once (dom-3's where over
;; nothing and its trace are no-ops). One with contained resources runs them as programmed.
(define observation-constraints
  '("text.`div`.exists()" "dataAbsentReason.empty() or value.empty()"
    "contained.meta.versionId.empty() and contained.meta.lastUpdated.empty()" "contained.meta.security.empty()"
    "contained.where(((((('#' + id) in (((%resource.descendants().reference | %resource.descendants().as(canonical)) | %resource.descendants().as(uri)) | %resource.descendants().as(url))) or descendants().where(reference = '#').exists()) or descendants().where(as(canonical) = '#').exists()) or descendants().where(as(canonical) = '#').exists()).not()).trace('unmatched', id).empty()"
    "contained.contained.empty()"
    "value.empty() or component.code.where(coding.intersect(%resource.code.coding).exists()).empty()"))
(define (observation-constraint-group fallback)
  ;; fallback : (vectorof (Coll Externals -> Coll)) — the programs, for an Observation with contained
  (lambda (root ext)
    (define n (car root))
    (define text (once n 'text))
    (define div? (pair? (append* (for/list ([t (in-list text)]) (once t 'div)))))
    (define contained (once n 'contained))
    (define (or-fallback k thunk) (if (null? contained) (thunk) ((vector-ref fallback k) root ext)))
    (vector (list div?)
            (c1-b root ext)
            (or-fallback 2 (lambda () '(#t)))
            (or-fallback 3 (lambda () '(#t)))
            (or-fallback 4 (lambda () '(#t)))
            (or-fallback 5 (lambda () '(#t)))
            (c2-b root ext))))

(define groups
  (list (group 'g1-observation-search "every search branch of an Observation, the resource walked once"
               observation-branches 'search (lambda (fallback) observation-group))
        (group 'g2-observation-constraints "every root constraint of an Observation, `contained` read once"
               observation-constraints 'constraints observation-constraint-group)))
