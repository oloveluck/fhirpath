#lang racket/base

;;; ir-pass-test.rkt — passes tested as TEXT (in the manner of LLVM's and MLIR's FileCheck tests):
;;; each file of tests/ir-passes/ holds a program in the IR's text, the pass to run, and the program
;;; the pass must make, also as text:
;;;   (pass Name Root)     the pass (ir/optimize's names) and the root type the program is lowered for
;;;   (input Program)      the program given (slots may be left out: they are given, ir/address)
;;;   (expect Program)     what the pass must answer (likewise)
;;; Comments say what the pass does there and the FHIRPath it came from. The input must verify as a
;;; FHIRPath program, the pass must change it (else the test says nothing), and its answer must be
;;; the expected program: compared as programs and as canonical text, the text shown when they differ.
;;; A new case is a new file; `raco test` reads them all.

(require rackunit racket/list racket/file racket/path racket/runtime-path
         (only-in fhir/r5/schemas)
         fhir/ir/ast
         (only-in fhir/ir/print ir->text)
         (only-in fhir/ir/read datum->ir)
         (only-in fhir/ir/check verify problem-message)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in (submod fhir/ir/address unchecked) address-program)
         (only-in "../ir/catalogue.rkt" fhirpath-dialect)
         (only-in "../ir/optimize.rkt" optimize pass-order))

(define-runtime-path cases-dir "ir-passes")

(define (problems p) (verify p #:addressed? #t #:dialect fhirpath-dialect #:step-check fhir-step-problem))

;; a-case : Path -> (values Symbol Symbol|#f Program Program)   the pass, the root, input and expected
(define (a-case file)
  (define forms (with-input-from-file file (lambda () (for/list ([d (in-port read)]) d))))
  (define (part tag) (or (for/first ([f (in-list forms)] #:when (and (pair? f) (eq? (car f) tag))) (cdr f))
                         (error 'ir-pass-test "~a has no (~a …)" file tag)))
  (define pass (part 'pass))
  (values (car pass) (cadr pass)
          (address-program (datum->ir (car (part 'input))))
          (address-program (datum->ir (car (part 'expect))))))

(define files (sort (for/list ([f (in-list (directory-list cases-dir #:build? #t))]
                               #:when (regexp-match? #rx"[.]ir-test$" (path->string f)))
                      f)
                    path<?))
(check-true (>= (length files) 8))
(define passes-tested
  (for/list ([f (in-list files)])
    (define-values (pass root input expected) (a-case f))
    (define name (path->string (file-name-from-path f)))
    (check-not-false (assq pass pass-order) (format "~a: no pass ~a" name pass))
    (check-equal? (map problem-message (problems input)) '() (format "~a: the input verifies" name))
    (check-not-equal? input expected (format "~a: the pass is expected to change the program" name))
    (define got (optimize input root (list pass) #:verify problems))
    (unless (equal? got expected)
      (printf "~a: pass ~a\n-- expected\n~a-- got\n~a" name pass (ir->text expected) (ir->text got)))
    (check-equal? (ir->text got) (ir->text expected) name)
    (check-equal? got expected name)
    pass))
;; the cases cover the passes the IR's guide names: types, fold, scopes, fuse (and empties, hoist)
(check-equal? (sort (remove-duplicates passes-tested) symbol<?) '(empties fold fuse hoist scopes types))
