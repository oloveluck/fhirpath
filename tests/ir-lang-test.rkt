#lang racket/base

;;; ir-lang-test.rkt — `#lang fhir/ir fhirpath` as a module (the fhir repository's docs/core-ir.md
;;; 3.6): a file holding one IR program in the IR's text is read and VERIFIED when it is built, the
;;; built module holds the program as a literal (neither the IR's reader nor FHIRPath's lowering is
;;; loaded with it), the dialect's module is what the build depended on, a mistake is a build error
;;; at its line and column, and `racket file.ir input.json` runs it on a back end of the dialect.

(require rackunit racket/file racket/port racket/system racket/string
         (only-in fhir/ir/read text->ir)
         (only-in fhir/ir/print ir->text)
         (submod fhir/lang/kept testing)
         (only-in compiler/compilation-path get-compilation-dir+name))

;; the program: name.where(use = 'official').given.first() over a Patient, as a person writes it
(define body #<<EOF
;; name.where(use = 'official').given.first(), over a Patient
(ir-unit 4 R5
  (expr-program ($focus $this $index $total)
    (coll Any)
    (call fp.first
      (nav (each filter
                 (nav (var $focus) (field name many Patient))
                 $this
                 (call fp.is-true
                   (call fp.op.= (nav (var $this) (field use HumanName)) (lit "official" (system String)))))
           (field given many HumanName)))))
EOF
  )

(define dir (make-temporary-directory "ir-lang-~a"))
;; file : String String -> Path   a #lang fhir/ir fhirpath file of that body in the directory
(define (file name text)
  (define f (build-path dir name))
  (display-to-file (string-append "#lang fhir/ir fhirpath\n" text "\n") f #:exists 'replace)
  f)

(define given (file "given.ir" body))
(build! given)

;; the built module provides the program the text reads as, and loads no reader and no lowering
(in-new-namespace
 (lambda ()
   (define p (dynamic-require given 'program))
   (check-equal? p (vector-ref (struct->vector (text->ir body)) 3))
   (check-equal? (dynamic-require given 'release) 'R5)
   (check-equal? (dynamic-require given 'dialect) 'fhirpath)
   (for ([m (in-list '("fhir/ir/read.rkt" "fhir/ir/lang/reader.rkt" "fhir/ir/check.rkt"
                       "fhirpath/ir/dialect.rkt" "fhirpath/ir/lower.rkt" "fhirpath/parser/parse.rkt"))])
     (check-false (declared? m) m))))

;; what the build depended on: the dialect's module, so `raco make` builds the file again when the
;; language changes (a module dependency in the .dep file, as compiler/cm-accomplice records one)
(define-values (zo-dir zo-name) (get-compilation-dir+name given))
(check-not-false (member '(collects #"fhirpath" #"ir" #"dialect.rkt")
                         (call-with-input-file (build-path zo-dir (path-add-extension zo-name #".dep")) read)))

;; run : Path (Listof String) -> (values String String)   racket <file> args…: output and errors
(define (run f . args)
  (define out (open-output-string))
  (define err (open-output-string))
  (parameterize ([current-output-port out] [current-error-port err])
    (apply system* (find-executable-path "racket") (path->string f) args))
  (values (get-output-string out) (get-output-string err)))

(define patient (build-path dir "patient.json"))
(display-to-file "{\"resourceType\":\"Patient\",\"id\":\"a\",\"name\":[{\"use\":\"usual\",\"given\":[\"Bo\"]},{\"use\":\"official\",\"given\":[\"Ann\",\"Marie\"]}]}"
                 patient)
(for ([b (in-list '("ir-closure" "ir-tree"))])
  (define-values (o e) (run given "--backend" b (path->string patient)))
  (check-equal? (string-normalize-spaces o) "[ \"Ann\" ]" b)
  (check-equal? e "" b))
;; with no input it prints the program's canonical text, which reads back as the program
(let-values ([(o e) (run given)])
  (check-equal? (text->ir o) (text->ir body))
  (check-equal? o (ir->text (text->ir body))))

;; build-error : String String -> String   the message a file of that body fails to build with
(define (build-error name text)
  (define f (file name text))
  (with-handlers ([exn:fail? exn-message]) (build! f) "built"))

;; a mistake is a build error at its own line (the #lang line is line 1)
(define (mutated from to) (string-replace body from to #:all? #f))
(check-regexp-match #rx"misspelt[.]ir:11:34: .*uze.*HumanName"
                    (build-error "misspelt.ir" (mutated "(field use HumanName)" "(field uze HumanName)")))
(check-regexp-match #rx"unbound[.]ir:11:39: .*not bound"
                    (build-error "unbound.ir" (mutated "(nav (var $this)" "(nav (var $that)")))
(check-regexp-match #rx"literal[.]ir:11:79: ir parse error: a literal"
                    (build-error "literal.ir" (mutated "(lit \"official\" (system String))" "(lit 1.5)")))
(check-regexp-match #rx"operation[.]ir:6:[0-9]+: .*fp[.]frist"
                    (build-error "operation.ir" (mutated "fp.first" "fp.frist")))
(check-regexp-match #rx"version[.]ir:3:10: .*IR version 99"
                    (build-error "version.ir" (mutated "(ir-unit 4 R5" "(ir-unit 99 R5")))
(check-regexp-match #rx"dialect fhirpath takes"
                    (build-error "form.ir" "(map-program (map (groups) (constants)))"))

(delete-directory/files dir)
