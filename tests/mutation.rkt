#lang racket/base

;;; mutation.rkt — mutation analysis of the IR lowering and its back ends (DeMillo, Lipton & Sayward
;;; 1978: a test suite is as good as the faults it tells apart; its score is the share of mutants
;;; it kills). NOT run by `raco test` (info.rkt omits it): it takes about a minute a mutant.
;;;
;;;   racket tests/mutation.rkt [--only name,…] [--keep]
;;;
;;; The package is copied into the scratch directory given by FHIRPATH_MUTATION_DIR (else the
;;; system's temporary directory), its compiled files deleted and compiled once; the copy shadows
;;; the installed fhirpath through PLTCOLLECTS (collection paths come before the package links).
;;; Then each mutant — one textual change to ir/lower.rkt, ir/tree.rkt, ir/closure.rkt, ir/input.rkt
;;; or ir/catalogue.rkt, or (phase 2) to an optimization pass (ir/fold.rkt, ir/typetest.rkt,
;;; ir/fuse.rkt) or what the passes rely on (ir/effects.rkt, ir/types.rkt), which must match its file
;;; exactly once — is applied alone, the IR's part of the tests is run in the copy, and the file is
;;; put back:
;;;   the ir/ modules' own tests and ir.rkt's; tests/evaluator-r5-test.rkt and evaluator-test.rkt
;;;   (the published material on every arm, the optimization arms among them, every lowered and
;;;   optimized program verified, the step types and the effects held to what programs do);
;;;   generated-test.rkt; lower-test.rkt; traits-test.rkt; optimize-test.rkt (the rules exhaustively,
;;;   the pipeline's laws).
;;; --only names mutants; --phase2 runs the optimization passes' mutants alone; --chez the code
;;; generator's (ir/chez.rkt, phase 8) with its tests alone (chez-test-files).
;;; A mutant is KILLED when a test fails (or the copy no longer compiles: counted apart, as
;;; stillborn) and SURVIVES when every test passes. A surviving mutant is either killed by a new
;;; test or shown equivalent (EQUIVALENT below says why); the report prints both.
;;; The copy is deleted at the end unless --keep.

(require racket/list racket/string racket/file racket/path racket/system racket/port racket/cmdline)

;; A Mutant is (mutant Name File Old New Why): Old replaced by New in File (relative to the package).
(struct mutant (name file old new why) #:transparent)

(define mutants
  (list
   ;; ---- ir/lower.rkt ---------------------------------------------------------------------------
   (mutant 'lower-binop-swapped "ir/lower.rkt" "(call (operator-id op) (sub l) (sub r))" "(call (operator-id op) (sub r) (sub l))"
           "a binary operator's operands swapped")
   (mutant 'lower-union-scope "ir/lower.rkt" "(call 'fp.op.union (scope (sub (union-branch l))) (scope (sub (union-branch r))))"
           "(call 'fp.op.union (sub (union-branch l)) (scope (sub (union-branch r))))" "a union operand's scope dropped")
   (mutant 'lower-union-branch "ir/lower.rkt" "(scope (sub (union-branch l)))" "(scope (sub l))" "union-branch not applied")
   (mutant 'lower-arg-scope "ir/lower.rkt" "(scope (in-focus a))" "(in-focus a)" "an eager argument's scope dropped")
   (mutant 'lower-and-or "ir/lower.rkt" "[(and or) (ir-lazy-call (operator-id op)" "[(and or) (ir-lazy-call (operator-id (if (eq? op 'and) 'or 'and))"
           "and and or exchanged")
   (mutant 'lower-all-exists "ir/lower.rkt" "[(where) 'filter] [(select) 'map] [else name]" "[(where) 'filter] [(select) 'map] [(all) 'exists] [(exists) 'all] [else name]"
           "all and exists exchanged (each kind)")
   (mutant 'lower-where-select "ir/lower.rkt" "[(where) 'filter] [(select) 'map] [else name]" "[(where) 'map] [(select) 'map] [else name]"
           "where made a map")
   (mutant 'lower-repeat-all "ir/lower.rkt" "[('repeat (list c)) (values (ir-each 'repeat s" "[('repeat (list c)) (values (ir-each 'repeat-all s"
           "repeat made repeat-all")
   (mutant 'lower-choice-order "ir/lower.rkt" "(values (step-choice name S (choice-members-for S name)) #f)"
           "(values (step-choice name S (reverse (choice-members-for S name))) #f)" "a choice step's members reversed")
   (mutant 'lower-field-many "ir/lower.rkt" "(values (step-field name (not (eqv? (schema-field-max f) 1)) S)"
           "(values (step-field name (eqv? (schema-field-max f) 1) S)" "a field step's many? inverted")
   (mutant 'lower-select-type "ir/lower.rkt" "(and (eq? name 'where) S))" "S)" "select's items given the subject's type")
   (mutant 'lower-crit-focus "ir/lower.rkt" "(define (per-item a) (let-values ([(x _) (lower a S S)]) x))"
           "(define (per-item a) (let-values ([(x _) (lower a T this-T)]) x))" "a loop body typed by the call's focus")
   (mutant 'lower-sort-minus "ir/lower.rkt" "[(fp-unop '- inner) (cons (per-item inner) 'desc)]" "[(fp-unop '- inner) (cons (per-item inner) 'asc)]"
           "a key -k sorted ascending")
   (mutant 'lower-is-as "ir/lower.rkt" "(call (if (eq? op 'is) 'fp.op.is 'fp.op.as)" "(call (if (eq? op 'is) 'fp.op.as 'fp.op.is)"
           "the is and as operators exchanged")
   (mutant 'lower-lazy-eager "ir/lower.rkt" "(values (if lazy?" "(values (if #f" "a lazy function called eagerly")
   (mutant 'lower-fail-subject "ir/lower.rkt" "[problem (values (fail (list s) 'semantic problem) #f)]" "[problem (values (fail '() 'semantic problem) #f)]"
           "a refused call raises before its subject is evaluated")
   (mutant 'lower-index-swapped "ir/lower.rkt" "(values (call 'fp.op.index t i) S)" "(values (call 'fp.op.index i t) S)" "t[i]'s operands swapped")
   (mutant 'lower-children "ir/lower.rkt" "[('children '()) (values (ir-nav s (step-children) #f) #f)]"
           "[('children '()) (values (ir-nav s (step-descendants) #f) #f)]" "children() made descendants()")
   (mutant 'lower-truth "ir/lower.rkt" "(if (memq kind test-kinds) (call truth-op (per-item c)) (per-item c))" "(per-item c)"
           "a test body not passed through the truth op")
   (mutant 'lower-agg-init-type "ir/lower.rkt" "(lower (car init) S this-T)" "(lower (car init) T this-T)" "aggregate's init typed by the call's focus")
   (mutant 'lower-same-type "ir/lower.rkt" "'(first last tail single skip take distinct intersect exclude trace)"
           "'(first last tail single skip take distinct intersect exclude trace count)" "count() said to keep its subject's type")
   ;; ---- ir/tree.rkt ---------------------------------------------------------------------------
   (mutant 'tree-filter "ir/tree.rkt" "[(filter) (for/list ([x (in-list s)] [i (in-naturals)] #:when (run x i)) x)]"
           "[(filter) (for/list ([x (in-list s)] [i (in-naturals)] #:unless (run x i)) x)]" "filter keeps what fails")
   (mutant 'tree-all "ir/tree.rkt" "[(all) (list (for/and ([x (in-list s)] [i (in-naturals)]) (run x i)))]"
           "[(all) (list (for/or ([x (in-list s)] [i (in-naturals)]) (run x i)))]" "all as or")
   (mutant 'tree-exists "ir/tree.rkt" "[(exists) (list (pair? (for/list" "[(exists) (list (null? (for/list" "exists inverted")
   (mutant 'tree-if "ir/tree.rkt" "(if (tree-eval c coll e) (tree-eval t coll e) (tree-eval f coll e))"
           "(if (tree-eval c coll e) (tree-eval f coll e) (tree-eval t coll e))" "if's branches exchanged")
   (mutant 'tree-agg-init "ir/tree.rkt" "(define start (if init (tree-eval init s e) '()))" "(define start (if init (tree-eval init coll e) '()))"
           "aggregate's init against the outer focus")
   (mutant 'tree-let-scope "ir/tree.rkt" "(define e* (env-clone-vars e))" "(define e* e)" "a let's scope not its own")
   (mutant 'tree-sort-dir "ir/tree.rkt" "(cons (car k) (eq? (cdr k) 'desc))" "(cons (car k) (eq? (cdr k) 'asc))" "sort directions inverted")
   (mutant 'tree-map-index "ir/tree.rkt" "(define (run x i) (tree-eval body (list x) (proj-env e x i)))" "(define (run x i) (tree-eval body (list x) (proj-env e x 0)))"
           "$index always 0 in a loop")
   (mutant 'tree-call-order "ir/tree.rkt" "(apply (operation op) e colls)" "(apply (operation op) e (reverse colls))" "a call's operands reversed")
   ;; ---- ir/closure.rkt ------------------------------------------------------------------------
   (mutant 'closure-call2 "ir/closure.rkt" "(let* ([a (c0 coll e)] [b (c1 coll e)]) (impl e a b))" "(let* ([b (c1 coll e)] [a (c0 coll e)]) (impl e a b))"
           "a two-operand call's operands evaluated right to left")
   (mutant 'closure-call2-swap "ir/closure.rkt" "(let* ([a (c0 coll e)] [b (c1 coll e)]) (impl e a b))" "(let* ([a (c0 coll e)] [b (c1 coll e)]) (impl e b a))"
           "a two-operand call's operands swapped")
   (mutant 'closure-filter "ir/closure.rkt" "#:when (cb (list x) (proj-env e x i))) x))]" "#:unless (cb (list x) (proj-env e x i))) x))]"
           "filter keeps what fails")
   (mutant 'closure-let-scope "ir/closure.rkt" "(lambda (coll e) (cb coll (env-clone-vars e)))" "(lambda (coll e) (cb coll e))" "an empty let's scope dropped")
   (mutant 'closure-focus-nav "ir/closure.rkt" "[(ir-var '$focus _ _) (lambda (coll e) (nav coll))]" "[(ir-var '$focus _ _) (lambda (coll e) (nav (env-this e)))]"
           "a step of the focus reads $this")
   (mutant 'closure-literal-error "ir/closure.rkt" "(if value (lambda (coll e) value) (lambda (coll e) (lit->coll lit)))" "(lambda (coll e) (or value '()))"
           "a literal that is an error answers nothing")
   (mutant 'closure-agg-index "ir/closure.rkt" "(cb (list x) (env-with-total (proj-env e x i) total))" "(cb (list x) (env-with-total (proj-env e x 0) total))"
           "$index always 0 in aggregate")
   (mutant 'closure-sort-default "ir/closure.rkt" "[(null? keys) (lambda (coll e) (sort (cs coll e) (lambda (x y) (< (sys-cmp x y) 0))))]"
           "[(null? keys) (lambda (coll e) (sort (cs coll e) (lambda (x y) (> (sys-cmp x y) 0))))]" "sort() descending")
   ;; ---- ir/input.rkt --------------------------------------------------------------------------
   (mutant 'input-choice-first "ir/input.rkt" "(append-map (lambda (k) (field-values item k)) keys)" "(field-values item (car keys))"
           "a choice reads its first member only")
   (mutant 'input-choice-guard "ir/input.rkt" "[(and (fhir? item) (eq? (fhir-type item) type) (eq? (fhir-ref item name no-field) no-field))"
           "[(and (fhir? item) (eq? (fhir-ref item name no-field) no-field))" "a choice step's type guard dropped")
   (mutant 'input-choice-fallback "ir/input.rkt" "[else (other (list item))]))" "[else '()]))" "an item of another type answers nothing")
   (mutant 'input-children "ir/input.rkt" "[(step-children) (lambda (coll) (append-map node-children coll))]"
           "[(step-children) (lambda (coll) (append-map node-children (reverse coll)))]" "children() of the items in reverse")
   ;; ---- ir/catalogue.rkt (the operations the back ends run) ----------------------------------
   (mutant 'catalogue-and-short "ir/catalogue.rkt" "(if (equal? lv (list #f)) (list #f) (apply-binop 'and lv (ev (cadr operands) coll e)))"
           "(apply-binop 'and lv (ev (cadr operands) coll e))" "and no longer short-circuits")
   (mutant 'catalogue-is-true "ir/catalogue.rkt" "(lambda (e c) (eq? #t (as-sys c))))" "(lambda (e c) (pair? c)))" "the truth test: not empty")
   (mutant 'catalogue-fail-kind "ir/catalogue.rkt" "(fp-error (car (list-ref colls (- n 2))) (car (list-ref colls (- n 1))))"
           "(fp-error 'execution (car (list-ref colls (- n 1))))" "fp.fail raises every error as an execution error")
   ;; ==== the optimization passes (phase 2, 2026-12-10) ===========================================
   ;; ---- ir/fold.rkt -----------------------------------------------------------------------------
   (mutant 'fold-raising "ir/fold.rkt" "(with-handlers ([exn:fail? (lambda (_) 'raised)])" "(with-handlers ([exn:fail? (lambda (_) '())])"
           "a fold that folds a raising operation (to nothing)")
   (mutant 'fold-selector-closed "ir/fold.rkt" "    [(? ir-new?) #f]" "    [(ir-new _ fs _) (andmap (lambda (f) (closed? (cdr f))) fs)]"
           "a selector taken as closed, though it reads its input (found when the IR became the default)")
   (mutant 'fold-effects "ir/fold.rkt" "#:when (null? (fx-kinds (of x cx)))" "#:when #t"
           "a node that reads the clock or traces folded")
   (mutant 'fold-closed "ir/fold.rkt" "[(or (? ir-var?) (? ir-ext?)) #f]" "[(? ir-var?) #f]" "an external taken for a constant")
   (mutant 'fold-and-guard "ir/fold.rkt" "(list (? pure-one?) (? (lambda (b) (lit-is? b #f)))) l) (lit #f l)]"
           "(list _ (? (lambda (b) (lit-is? b #f)))) l) (lit #f l)]" "A and false folded whatever A may raise")
   (mutant 'fold-or-value "ir/fold.rkt" "[(ir-lazy-call 'fp.op.or (list (? (lambda (a) (lit-is? a #t))) _) l) (lit #t l)]"
           "[(ir-lazy-call 'fp.op.or (list (? (lambda (a) (lit-is? a #t))) _) l) (lit #f l)]" "true or B folded to false")
   (mutant 'fold-readback "ir/fold.rkt" "(equal? (with-handlers ([exn:fail? (lambda (_) #f)]) (lit->coll (fhirpath-literal l))) (list v))"
           "#t" "a value's literal not read back")
   (mutant 'fold-truth "ir/fold.rkt" "[(? truth?) x]" "[(? truth?) #:when #f x]" "a test (a Truth) folded like a value")
   (mutant 'scopes-binds "ir/fold.rkt" "#:when (not (memq 'binds (fx-kinds (of b (place-cx pl))))) b]" "b]"
           "a scope that defines a name removed")
   ;; ---- ir/typetest.rkt -------------------------------------------------------------------------
   (mutant 'type-holds-none "ir/typetest.rkt" "[(memq T (anc S)) 'holds]" "[(memq T (anc S)) 'none]" "a type test that holds folded as one that does not")
   (mutant 'type-subtype "ir/typetest.rkt" "[(memq S (anc T)) #f]" "[(memq S (anc T)) 'none]" "a test of a type built on S said to hold of none")
   (mutant 'type-as-card "ir/typetest.rkt" "#:when (at-most-one? (card s))" "#:when #t" "as() of several (which raises) decided")
   (mutant 'type-is-card "ir/typetest.rkt" "#:when (and (eq? (card s) 'one) (pure? s))" "#:when (pure? s)" "is of none or several decided")
   (mutant 'type-head "ir/typetest.rkt" "(memq n (fhir-ancestors S)) (memq 'Resource (fhir-ancestors n))" "(memq n (fhir-ancestors S))"
           "a head naming a datatype ancestor taken for the focus")
   (mutant 'type-none-impure "ir/typetest.rkt" "[(none) (if (pure? s) (empty-lit l) x)]\n         [else x])]\n      [(ir-call 'fp.as"
           "[(none) (empty-lit l)]\n         [else x])]\n      [(ir-call 'fp.as" "ofType of none folded though its subject raises")
   ;; ---- ir/fuse.rkt -----------------------------------------------------------------------------
   (mutant 'fuse-any-guard "ir/fuse.rkt" "[(ir-each 'exists s n (? pure-body? b) l) (ir-each 'any s n b l)]"
           "[(ir-each 'exists s n b l) (ir-each 'any s n b l)]" "exists stops early through a test that may raise")
   (mutant 'fuse-first-guard "ir/fuse.rkt" "[(ir-call 'fp.first (list (and f (ir-each 'filter s n (? pure-body? b) _))) l)"
           "[(ir-call 'fp.first (list (and f (ir-each 'filter s n b _))) l)" "first() stops early through a test that may raise")
   (mutant 'fuse-empty-not "ir/fuse.rkt" "(ir-call 'fp.not (list (fuse (ir-each 'exists s n b (locs f)) pl)) l)]"
           "(fuse (ir-each 'exists s n b (locs f)) pl)]" "empty() of a filter made exists() (the not dropped)")
   (mutant 'fuse-index "ir/fuse.rkt" "(ir-lit 0 _ _)) l)" "(ir-lit _ _ _)) l)" "where(p)[i] made find() whatever i")
   ;; ---- ir/effects.rkt (FHIRPath's facts) and ir/types.rkt --------------------------------------
   (mutant 'facts-several "ir/effects.rkt" "[(equal? cause several) (within-cardinality? e parts)]" "[(equal? cause several) #t]"
           "the several-items cause always settled")
   (mutant 'facts-focus "ir/effects.rkt" "(if (or (eq? where 'item) (and typed? (eq? where 'root))) 'one 'many)" "'one"
           "the focus said to hold one item everywhere")
   (mutant 'facts-step "ir/effects.rkt" "[(or (step-dyn n) (step-field n _ _) (step-choice n _ _)) (resource-type-name? n)]"
           "[(or (step-dyn n) (step-field n _ _) (step-choice n _ _)) #f]" "a step naming another resource type said not to raise")
   (mutant 'facts-literal "ir/effects.rkt" "[(not coll) (fx '() #t 'many)]" "[(not coll) (fx '() #f 'one)]" "a literal that raises said not to")
   (mutant 'facts-lazy "ir/effects.rkt" "(if (or (memq op '(fp.op.and fp.op.or)) (zero? i)) where 'unknown)" "where"
           "a lazy function's arguments evaluated where it stands")
   (mutant 'types-map "ir/types.rkt" "[(ir-each (or 'filter 'find) s _ _ _) (sub s)]" "[(ir-each _ s _ _ _) (sub s)]"
           "select() typed as its source")
   (mutant 'types-repeat "ir/types.rkt" "[((ir-each (or 'repeat 'repeat-all) _ _ _ _) 'body) (cons #f #f)]" ""
           "repeat's body typed as its source's items")
   ;; ---- the catalogue's narrowed claims, and the back ends' new loops ---------------------------
   (mutant 'catalogue-amp-raises "ir/catalogue.rkt" "[(memq op '(union ~ !~ = !=)) '()]" "[(memq op '(union ~ !~ = != &)) '()]"
           "& said to raise nothing")
   (mutant 'tree-any "ir/tree.rkt" "[(any) (list (for/or ([x (in-list s)] [i (in-naturals)]) (run x i)))]"
           "[(any) (list (for/and ([x (in-list s)] [i (in-naturals)]) (run x i)))]" "any as all")
   (mutant 'closure-find "ir/closure.rkt" "(or (for/first ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) (list x)) '()))]"
           "(or (for/last ([x (in-list s)] [i (in-naturals)] #:when (cb (list x) (proj-env e x i))) (list x)) '()))]" "find the last item that holds")))

;; chez-mutants : (listof Mutant)   the code generator's (ir/chez.rkt, phase 8): an operand order, an
;; argument order, a loop's test, a register, the error rule, a split subtree's focus, a scope
(define chez-mutants
  (list
   (mutant 'chez-operands-reversed "ir/chez.rkt"
           "`(let* ,(for/list ([n (in-list names)] [o (in-list operands)]) `[,n ,(gen st o c e)])"
           "`(let* ,(reverse (for/list ([n (in-list names)] [o (in-list operands)]) `[,n ,(gen st o c e)]))"
           "a call's operands evaluated right to left")
   (mutant 'chez-arguments-swapped "ir/chez.rkt" "(,impl ,e ,@names)))" "(,impl ,e ,@(reverse names))))"
           "a call's arguments given in reverse")
   (mutant 'chez-filter-unless "ir/chez.rkt" "[(filter) (over `(for/list ([,x (in-list ,s)] [,i (in-naturals)] #:when ,run) ,x))]"
           "[(filter) (over `(for/list ([,x (in-list ,s)] [,i (in-naturals)] #:unless ,run) ,x))]" "filter keeps what fails")
   (mutant 'chez-any-all "ir/chez.rkt" "[(any) (over `(list (for/or" "[(any) (over `(list (for/and" "any as all")
   (mutant 'chez-index-zero "ir/chez.rkt" "[,e2 (proj-env ,e ,x ,i)]) ,(gen st body c2 e2)))" "[,e2 (proj-env ,e ,x 0)]) ,(gen st body c2 e2)))"
           "$index always 0 in a loop")
   (mutant 'chez-total-this "ir/chez.rkt" "[(ir-var '$total _ _) `(env-total ,e)]" "[(ir-var '$total _ _) `(env-this ,e)]"
           "$total read from $this's register")
   (mutant 'chez-raising-literal "ir/chez.rkt" "(if value (const st value) `(lit->coll ,(const st lit)))" "(const st (or value '()))"
           "a literal that raises answers nothing (the error rule)")
   (mutant 'chez-if-swapped "ir/chez.rkt" "`(if ,(gen st t c e) ,(gen st then c e) ,(gen st else c e))]"
           "`(if ,(gen st t c e) ,(gen st else c e) ,(gen st then c e))]" "if's branches exchanged")
   (mutant 'chez-agg-init-focus "ir/chez.rkt" "[,total ,(if init (gen st init s e) ''())])" "[,total ,(if init (gen st init c e) ''())])"
           "aggregate's initial value read against the outer focus")
   (mutant 'chez-lazy-reversed "ir/chez.rkt" "(set-state-operands! st (cons `[,ops (list ,@names)] (state-operands st)))"
           "(set-state-operands! st (cons `[,ops (list ,@(reverse names))] (state-operands st)))" "a lazy operation's operands in reverse")
   (mutant 'chez-sort-desc "ir/chez.rkt" "`(cons ,(operand st (car k)) ,(eq? (cdr k) 'desc))" "`(cons ,(operand st (car k)) ,(eq? (cdr k) 'asc))"
           "a sort key's direction inverted")
   (mutant 'chez-split-root "ir/chez.rkt" "`(,(const st (chez-compile x)) ,c ,e)" "`(,(const st (chez-compile x)) %c0 ,e)"
           "a split subtree run over the program's root focus")
   (mutant 'chez-scope-shared "ir/chez.rkt" "`(let ([,e2 (env-clone-vars ,e)]) ,(gen st body c e2))]" "`(let ([,e2 ,e]) ,(gen st body c e2))]"
           "a scope shares its enclosing variables")))

;; phase2-mutants : -> (listof Mutant)   those of the optimization passes (fold-raising onward)
(define (phase2-mutants) (or (memf (lambda (m) (eq? (mutant-name m) 'fold-raising)) mutants) '()))

;; EQUIVALENT : Name -> String   mutants shown to change nothing observable, and why. None now.
;; Four were claimed so in the first run ("types only cost": lower-select-type, lower-crit-focus,
;; lower-agg-init-type, lower-same-type — a wrongly claimed type changes no answer, which the erasure
;; arms show). That is true of today's back ends and false for an optimizer that trusts a step's
;; type, so the claim was checked instead (evaluator-harness.rkt `check-step-types`: every item that
;; reaches a typed step is of its type) and the generator writes steps after calls: all four are
;; killed. A mutant added later that cannot be killed goes here, with the reason.
(define equivalent
  (hash 'fold-truth
        (string-append "the clause that keeps a test (a call of fp.is-true) out of the fold restates what the closed "
                       "rule already does: computing a test answers a Boolean, not a collection, and `(list? v)` "
                       "refuses it — so no test is ever folded, with the clause or without (kept for the reader)")
        'fold-readback
        (string-append "every value FHIRPath computes has a literal that reads back as itself: probed over the 67 System "
                       "values HL7's R4 suite computes and 22 written edges (datetimes of every precision with fractions and "
                       "zones, times, calendar and UCUM quantities, Longs past 32 bits, scales to 8 places), none read back "
                       "otherwise. The check is a guard for a value kind added later, which no value today exercises")))

;; ---- running ----------------------------------------------------------------------------------
;; MUTATION_TESTS=phase1 runs only the tests phase 1 had: the ir modules' own and the evaluator
;; differential over the published material, the tests/ files as phase 1 committed them (61cf2a6,
;; read with git from the package's own checkout: before the erased arms, the multi-base group and
;; the step-type guards). The score before this pass's tests. (The modules' own test submodules
;; are as they are now: they live in the files mutated, and their shape checks follow step-field's
;; third field.)
(define phase1? (equal? (getenv "MUTATION_TESTS") "phase1"))
(define phase1-commit "61cf2a6")
(define phase1-files '("tests/evaluator-harness.rkt" "tests/evaluator-test.rkt" "tests/evaluator-r5-test.rkt" "tests/material.rkt"))
;; chez-test-files : the code generator's own tests, ir.rkt's, and the evaluator differential and the
;; generated expressions (their ir-chez arms)
(define chez-test-files '("ir/chez.rkt" "ir.rkt" "tests/evaluator-r5-test.rkt" "tests/evaluator-test.rkt" "tests/generated-test.rkt"))
(define all-test-files
  (if phase1?
      '("ir/lower.rkt" "ir/tree.rkt" "ir/closure.rkt" "ir/input.rkt" "ir/catalogue.rkt" "ir.rkt"
        "tests/evaluator-r5-test.rkt" "tests/evaluator-test.rkt")
      '("ir/lower.rkt" "ir/tree.rkt" "ir/closure.rkt" "ir/input.rkt" "ir/catalogue.rkt" "ir.rkt"
        "ir/effects.rkt" "ir/types.rkt" "ir/fold.rkt" "ir/typetest.rkt" "ir/fuse.rkt" "ir/optimize.rkt"
        "tests/evaluator-r5-test.rkt" "tests/evaluator-test.rkt" "tests/generated-test.rkt"
        "tests/lower-test.rkt" "tests/traits-test.rkt" "tests/optimize-test.rkt")))

;; run : Path (listof String) -> (values Boolean String)   a command in the copy, with its output
(define (run dir args)
  (define out (open-output-string))
  (define ok?
    (parameterize ([current-directory (build-path dir "fhirpath")]
                   [current-output-port out] [current-error-port out]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "PLTCOLLECTS" (string-append (path->string dir) ":"))
      (apply system* (find-executable-path "raco") args)))
  (values ok? (get-output-string out)))

;; failing-files : String -> (listof String)   the test files raco test's output says failed: a
;; FAILURE or ERROR block, or a report of a differing evaluator, under its file's header
(define (failing-files log)
  (define-values (_ failed)
    (for/fold ([file #f] [failed '()]) ([line (in-list (string-split log "\n"))])
      (define header (regexp-match #rx"^raco test: (?:\\(submod )?\\(file \"([^\"]+)\"\\)" line))
      (cond [header (values (cadr header) failed)]
            [(and file (or (regexp-match? #rx"^(FAILURE|ERROR)" line) (regexp-match? #rx" [1-9][0-9]* differ" line)
                           (regexp-match? #rx"^[^ ].*(error|violation|does not verify)" line)))
             (values file (if (member file failed) failed (cons file failed)))]
            [else (values file failed)])))
  (reverse failed))

;; apply-mutant! : Path Mutant -> String   the file's text before (to put back); raises when Old is
;; not in the file exactly once
(define (apply-mutant! dir m)
  (define file (build-path dir "fhirpath" (mutant-file m)))
  (define text (file->string file))
  (define n (length (regexp-match-positions* (regexp-quote (mutant-old m)) text)))
  (unless (= n 1) (error 'mutation "~a: the text to change occurs ~a times in ~a" (mutant-name m) n (mutant-file m)))
  (call-with-output-file file #:exists 'truncate
    (lambda (o) (write-string (string-replace text (mutant-old m) (mutant-new m) #:all? #f) o)))
  text)

(module+ main
  (define only #f) (define keep? #f) (define check? #f) (define chez? #f)
  (command-line #:once-each
                [("--only") names "mutants to run (comma-separated)" (set! only (map string->symbol (string-split names ",")))]
                [("--keep") "keep the copy" (set! keep? #t)]
                [("--check") "only say whether each mutant's text occurs once in its file" (set! check? #t)]
                [("--phase2") "only the optimization passes' mutants" (set! only (map mutant-name (phase2-mutants)))]
                [("--chez") "only the code generator's mutants (ir/chez.rkt), with its tests" (set! only (map mutant-name chez-mutants)) (set! chez? #t)])
  (when check?
    (for ([m (in-list (append mutants chez-mutants))])
      (define text (file->string (collection-file-path (mutant-file m) "fhirpath")))
      (define n (length (regexp-match-positions* (regexp-quote (mutant-old m)) text)))
      (unless (= n 1) (printf "  ~a: ~a occurrences in ~a\n" (mutant-name m) n (mutant-file m))))
    (printf "mutation: ~a mutants checked\n" (length (append mutants chez-mutants)))
    (exit 0))
  (define base (or (getenv "FHIRPATH_MUTATION_DIR") (find-system-path 'temp-dir)))
  (define dir (make-temporary-file "fhirpath-mutation-~a" 'directory base))
  (define pkg (collection-file-path "eval.rkt" "fhirpath"))
  (define-values (src _n _d) (split-path pkg))
  (copy-directory/files src (build-path dir "fhirpath"))
  (define stale (for/list ([p (in-directory (build-path dir "fhirpath"))]
                           #:when (and (directory-exists? p) (member (path->string (file-name-from-path p)) '("compiled" ".git"))))
                  p))
  (for ([p (in-list stale)] #:when (directory-exists? p)) (delete-directory/files p))
  (when phase1?
    (for ([f (in-list phase1-files)])
      (define text (with-output-to-string
                     (lambda () (unless (system* (find-executable-path "git") "-C" (path->string src) "show" (format "~a:~a" phase1-commit f))
                                  (error 'mutation "git could not read ~a at ~a" f phase1-commit)))))
      (call-with-output-file (build-path dir "fhirpath" f) #:exists 'truncate (lambda (o) (write-string text o)))))
  (printf "mutation: the package copied to ~a; compiling it\n" dir) (flush-output)
  (define test-files (if chez? chez-test-files all-test-files))
  (define-values (built? log) (run dir (cons "make" test-files)))
  (unless built? (display log) (error 'mutation "the unmutated copy does not compile"))
  (define-values (clean? clean-log) (run dir (cons "test" test-files)))
  (unless clean? (display clean-log) (error 'mutation "the unmutated copy fails its tests"))
  (define chosen (if only (filter (lambda (m) (memq (mutant-name m) only)) (append mutants chez-mutants)) mutants))
  (define results
    (for/list ([m (in-list chosen)])
      (define before (apply-mutant! dir m))
      (define t0 (current-inexact-milliseconds))
      (define-values (compiled? clog) (run dir (cons "make" test-files)))
      (define-values (passed? tlog) (if compiled? (run dir (cons "test" test-files)) (values #f "")))
      (call-with-output-file (build-path dir "fhirpath" (mutant-file m)) #:exists 'truncate (lambda (o) (write-string before o)))
      (define verdict (cond [(not compiled?) 'stillborn] [passed? 'survived] [else 'killed]))
      ;; which tests killed it: the files whose run failed
      (define by (if (eq? verdict 'killed) (failing-files tlog) '()))
      (printf "  ~a ~a (~a s)~a\n" verdict (mutant-name m) (round (/ (- (current-inexact-milliseconds) t0) 1000))
              (if (pair? by) (format " — by ~a" (string-join by ", ")) ""))
      (flush-output)
      (list m verdict by)))
  (define (count-of v) (count (lambda (r) (eq? (cadr r) v)) results))
  ;; behaviour: killed by a test of what programs DO (the differential, generated, totality and
  ;; trait tests), not only by a module's own checks of the IR's exact shape
  (define behavioural (count (lambda (r) (and (eq? (cadr r) 'killed) (ormap (lambda (f) (regexp-match? #rx"^tests/" f)) (caddr r)))) results))
  (printf "mutation: ~a of the killed are killed by a test of behaviour (tests/…), the rest only by a module's own checks of the IR's shape\n" behavioural)
  (define survivors (for/list ([r (in-list results)] #:when (eq? (cadr r) 'survived)) (car r)))
  (define shown (filter (lambda (m) (hash-ref equivalent (mutant-name m) #f)) survivors))
  (printf "mutation: ~a mutants: ~a killed, ~a survived (~a shown equivalent), ~a stillborn; score ~a% (killed of the non-equivalent)\n"
          (length results) (count-of 'killed) (count-of 'survived) (length shown) (count-of 'stillborn)
          (let ([d (- (length results) (count-of 'stillborn) (length shown))])
            (if (zero? d) 100 (round (* 100 (/ (count-of 'killed) d))))))
  (for ([m (in-list survivors)])
    (printf "  survived ~a: ~a~a\n" (mutant-name m) (mutant-why m)
            (let ([w (hash-ref equivalent (mutant-name m) #f)]) (if w (format "\n    EQUIVALENT: ~a" w) "\n    NOT SHOWN EQUIVALENT"))))
  (unless keep? (delete-directory/files dir)))
