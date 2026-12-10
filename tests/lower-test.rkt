#lang racket/base

;;; lower-test.rkt — the lowering (ir/lower.rkt) is TOTAL, PURE and its output is data.
;;;   - every kind of node fhirpath's AST has (parser/ast.rkt's structs, read from its exports, so a
;;;     node kind added there fails here until it is lowered), every literal kind, every operator
;;;     and every function of functions.rkt is lowered by a clause of its own: nothing falls to the
;;;     catch-all ("cannot evaluate", "unknown operator"), a function of the catalogue is a call of
;;;     its entry, a loop, a sort, a fold or a step — never fp.fail;
;;;   - lowering never raises: every text of tests/corpus.rkt that parses (the HL7 suites, every
;;;     package expression, the generated and mutated texts, every short token sequence) is lowered
;;;     with no type and with three, and the program verifies (fhir/ir/check: addressed, FHIRPath's
;;;     dialect, the steps held to their types);
;;;   - it is deterministic: the same AST lowered twice gives equal programs;
;;;   - its output is data: written by fhir/ir/serialize and read back, it is the same program.
;;; (The IR's printer, fhir/ir/print, has no reader: its text drops a literal's type when it is
;;; 'Any and a position's span, so it is for people, and the round trip is fasl's.)

(require rackunit racket/list racket/match
         (only-in fhir/r5/schemas)
         fhir/ir/ast
         (only-in fhir/ir/check verify)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in fhir/ir/serialize ir->bytes bytes->ir)
         (only-in (submod "../functions.rkt" unchecked) function-names function-entry fn-min)
         (only-in "../parser/ast.rkt" fp-call fp-invoke fp-lit fp-binop fp-unop fp-desc fp-var)
         (only-in "../parser/parse.rkt" parse-fhirpath)
         (only-in "../ir/lower.rkt" lower-program)
         (only-in "../ir/catalogue.rkt" fhirpath-dialect binary-operators function-id)
         (only-in "corpus.rkt" parser-groups))

;; ok : Program -> (listof Problem)   everything the verifier can ask
(define (problems p) (verify p #:addressed? #t #:dialect fhirpath-dialect #:backend 'ir-tree #:step-check fhir-step-problem))

;; fails-in : Program -> (listof String)   the messages of the fp.fail calls in a program
(define (fails-in x)
  (match x
    [(ir-call 'fp.fail os _) (append (append-map fails-in os) (list (ir-lit-value (last os))))]
    [(? struct?) (append-map fails-in (cdr (vector->list (struct->vector x))))]
    [(? pair?) (append (fails-in (car x)) (fails-in (cdr x)))]
    [_ '()]))
;; ops-in : Program -> (listof Symbol)   every OpId called
(define (ops-in x)
  (match x
    [(or (ir-call op os _) (ir-lazy-call op os _)) (cons op (append-map ops-in os))]
    [(? struct?) (append-map ops-in (cdr (vector->list (struct->vector x))))]
    [(? pair?) (append (ops-in (car x)) (ops-in (cdr x)))]
    [_ '()]))
(define (lowered text [type 'Patient]) (lower-program (parse-fhirpath text) type))
(define catch-all #rx"^(cannot evaluate|unknown operator)")

;; ---- every node kind --------------------------------------------------------------------------
;; the AST's node kinds, from its exports (struct-out exports a struct's name as syntax)
(define-values (_variables exported) (module->exports 'fhirpath/parser/ast))   ; a struct's name is syntax
(define node-kinds
  (sort (for*/list ([phase (in-list exported)] #:when (eqv? (car phase) 0) [e (in-list (cdr phase))]
                    #:when (regexp-match? #rx"^fp-[a-z]+$" (symbol->string (car e)))
                    #:unless (regexp-match? #rx"[?]$" (symbol->string (car e))))
          (car e))
        symbol<?))
(define literal-kinds '(dec-lit qty-lit date-lit datetime-lit time-lit long-lit))
;; an example of every node kind and literal kind, as text
(define examples
  (hash 'fp-lit '("1" "'a'" "true" "{}" "1.50" "4 'mg'" "5 days" "@2014-01" "@2014-01-25T14:30:00Z" "@T12:00" "7L")
        'fp-invoke '("name" "name.given") 'fp-call '("name.first()" "where(true)") 'fp-index '("name[0]")
        'fp-binop '("1 + 2") 'fp-unop '("-1" "+1") 'fp-typeop '("name is HumanName" "name as HumanName")
        'fp-var '("$this" "$index" "$total") 'fp-extern '("%resource" "%`us-zip`")
        'fp-new '("Coding { system: 'x', code: 'y' }" "Coding { : }") 'fp-desc '("sort($this desc)")))
(check-equal? node-kinds (sort (hash-keys examples) symbol<?)
              "every node kind of parser/ast.rkt has examples here (a new kind must be lowered and listed)")
(for* ([(kind texts) (in-hash examples)] [t (in-list texts)])
  (define ast (parse-fhirpath t))
  (for ([type (in-list '(Patient #f))])
    (define p (lower-program ast type))
    (check-equal? (problems p) '() t)
    (check-equal? (filter (lambda (m) (regexp-match? catch-all m)) (fails-in p)) '() t)))
;; the literal kinds all reach the IR as its own literals, their lexemes kept
(check-equal? (sort (remove-duplicates (for/list ([t (in-list (hash-ref examples 'fp-lit))])
                                         (match (expr-program-expr (lowered t))
                                           [(ir-lit v _ _) (if (struct? v) (prefab-struct-key v) (if (exact-integer? v) 'integer (if (string? v) 'string (if (boolean? v) 'boolean v))))])))
                    (lambda (a b) (string<? (format "~a" a) (format "~a" b))))
              '(boolean empty integer lit-date lit-datetime lit-decimal lit-long lit-quantity lit-time string))
(check-equal? (expr-program-expr (lowered "1.50")) (ir-lit (lit-decimal "1.50") (ty-system 'Decimal) #f))
;; a variable that is none of the four, and desc outside a sort, are what the language refuses
(check-equal? (fails-in (lower-program (fp-call #f 'select (list (fp-desc (fp-lit 1)))) #f)) '("desc qualifies a key of sort(), and only there"))
(check-equal? (fails-in (lower-program (fp-var '$other) #f)) '("unknown variable $other"))

;; ---- every operator -----------------------------------------------------------------------------
(for ([op (in-list binary-operators)])
  (define p (lower-program (fp-binop op (fp-lit 1) (fp-lit 2)) #f))
  (check-equal? (problems p) '() (format "~a" op))
  (check-equal? (fails-in p) '() (format "~a" op))
  (check-not-false (memq (string->symbol (format "fp.op.~a" op)) (ops-in p)) (format "~a" op)))
(check-equal? (fails-in (lower-program (fp-binop 'nonsense (fp-lit 1) (fp-lit 2)) #f)) '("unknown operator nonsense"))
(check-equal? (fails-in (lower-program (fp-unop '* (fp-lit 1)) #f)) '("unknown operator *"))

;; ---- every function -------------------------------------------------------------------------------
;; f called with its least number of arguments (each a literal) is a call of its entry, or one of
;; the forms it is lowered to — never fp.fail
(define (form-of name n)
  (case name
    [(exists) (and (= n 1) ir-each?)]          ; exists() with no criterion is a lazy call of its entry
    [(where select all repeat repeatAll) ir-each?] [(sort) ir-sort?] [(aggregate) ir-aggregate?]
    [(children descendants) ir-nav?] [else #f]))
(define (forms x)
  (cond [(struct? x) (cons x (append-map forms (cdr (vector->list (struct->vector x)))))]
        [(pair? x) (append (forms (car x)) (forms (cdr x)))]
        [else '()]))
(for ([name (in-list (function-names))])
  (define n (fn-min (function-entry name)))
  (define ast (fp-call (fp-invoke #f 'name) name (for/list ([_ (in-range n)]) (fp-lit (if (memq name '(ofType is as)) 1 "x")))))
  (define typed-ast (if (memq name '(ofType is as)) (fp-call (fp-invoke #f 'name) name (list (fp-invoke #f 'HumanName))) ast))
  (for ([type (in-list '(Patient #f))])
    (define p (lower-program typed-ast type))
    (check-equal? (problems p) '() (format "~a" name))
    (check-equal? (fails-in p) '() (format "~a" name))
    (define form (form-of name n))
    (check-true (if form
                    (and (memf form (forms p)) #t)
                    (and (memq (function-id name) (ops-in p)) #t))
                (format "~a is lowered to its own form" name))))
;; an unknown function or a wrong number of arguments is fp.fail, raising as the walker does
(check-equal? (fails-in (lowered "nope(1)")) '("unknown function nope()"))
(check-equal? (fails-in (lowered "first(1)")) '("first() arity: got 1 args"))

;; ---- total, pure, data, over every corpus text ----------------------------------------------------
(define-values (texts parsed)
  (for*/fold ([texts 0] [asts '()]) ([g (in-list parser-groups)] [t (in-list (cdr g))])
    (define ast (with-handlers ([exn:fail? (lambda (_) #f)]) (parse-fhirpath t)))
    (values (add1 texts) (if ast (cons ast asts) asts))))
(define asts (remove-duplicates parsed))
(define bad
  (for*/list ([ast (in-list asts)] [type (in-list '(#f Patient Observation Questionnaire))]
              [why (in-value
                    (with-handlers ([exn:fail? (lambda (e) (format "raised: ~a" (exn-message e)))])
                      (define p (lower-program ast type))
                      (define q (lower-program ast type))
                      (cond [(pair? (problems p)) (format "does not verify: ~s" (problems p))]
                            [(not (equal? p q)) "lowered twice, two programs"]
                            [(not (equal? (ir-unit-program (bytes->ir (ir->bytes p))) p)) "not the same after serialize"]
                            [(ormap (lambda (m) (regexp-match? #rx"^cannot evaluate" m)) (fails-in p)) "a node fell to the catch-all"]
                            [else #f])))]
              #:when why)
    (list ast type why)))
(printf "  lowering: ~a corpus texts, ~a distinct ASTs, each lowered with no type and three: ~a problems\n" texts (length asts) (length bad))
(for ([b (in-list (take bad (min 5 (length bad))))]) (printf "    ~s\n" b))
(check-equal? (length bad) 0)
(check-true (> (length asts) 9000) "the corpus holds the texts it did (9,716 distinct ASTs on 2026-12-10)")
