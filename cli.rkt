#lang racket/base

;;; cli.rkt — `raco fhirpath`: the command line for the FHIRPath package.
;;;
;;;   raco fhirpath '<expression>' [resource.json] [--r4|--r5|--r6]
;;;       evaluate a FHIRPath expression against a FHIR JSON resource (default tower R5; with no
;;;       resource the expression runs over the empty collection) and print one result per line
;;;       (primitives as text, complex items as FHIR JSON)
;;;   raco fhirpath --tck [r5|r4]      run the official HL7 FHIRPath suite (floor-ratcheted; exit 1 on regression)
;;;   raco fhirpath --ucum-tck [-v]    run the official UCUM functional tests (floor-ratcheted)
;;; Exit codes: 0 ok · 1 FHIRPath error / regression · 2 usage.

(require (only-in fhirpath/render item->text)
         json
         (only-in fhirpath/parser/parse parse-fhirpath)
         (only-in fhirpath/eval eval-fhirpath)
         (only-in fhirpath/value item->system fp-long? fp-long-v fp-quantity? typeinfo? typeinfo-namespace typeinfo-name)
         (only-in fhirpath/decimal fp-decimal? decimal->string)
         (only-in fhirpath/quantity quantity->string)
         (only-in fhirpath/temporal-ops value->moment moment->string)
         (only-in fhir/model/node fhir?)
         (only-in fhir/serialize/read-json read-fhir-json)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/serialize/to-json node->jsexpr)
         (only-in fhir/result/result ok? ok-value err-error validation-error-message)
         (only-in fhir/release release-of release-named load-release-types! fhir-version-list)
         (only-in racket/list take)
         (only-in fhir/diagnostic diagnostic diagnostic-loc loc emit-diagnostics format-flag
                  exn:fail:diagnostic? exn:fail:diagnostic-diagnostic))

(provide evaluate)
;; report : diagnostic text -> exit 1   (format from --format)
(define current-format (make-parameter 'text))
(define (report d text)
  (emit-diagnostics (list d) #:format (current-format) #:text-of (lambda (_) text))
  (exit 1))
(define (with-source d source)
  (define l (diagnostic-loc d))
  (struct-copy diagnostic d [loc (if l (struct-copy loc l [source source]) (loc source #f #f #f #f))]))

;; evaluate : string (or/c path-string #f) string -> void
;; `version` names the FHIR release the resource is read by, as fhir/release reads one: "r4", "R5",
;; "4.0.1", "6.0.0-ballot4" …
(define (evaluate expr resource-file version)
  (load-release-types! (release-named version #:who 'fhirpath))
  (define root
    (cond [resource-file
           (define r (from-json (call-with-input-file resource-file read-fhir-json) #:lenient? #t))
           (unless (ok? r) (eprintf "~a: ~a\n" resource-file (validation-error-message (err-error r))) (exit 1))
           (list (ok-value r))]
          [else '()]))
  ;; a syntax error is a positioned diagnostic; an evaluation error a run diagnostic
  (define ast
    (with-handlers ([exn:fail:diagnostic? (lambda (e) (report (with-source (exn:fail:diagnostic-diagnostic e) "<expression>") expr))])
      (parse-fhirpath expr)))
  (define results
    (with-handlers ([exn:fail? (lambda (e) (report (diagnostic 'fhirpath 'run 'error (exn-message e) (loc "<expression>" #f #f #f #f)) expr))])
      (eval-fhirpath ast root)))
  (for ([v (in-list results)]) (displayln (item->text v))))

;; version-argument : args -> (values string args)   the version asked for — `--fhir-version v`, as
;; every command of the family takes it, or one of the short flags — and the arguments without it;
;; R5 when nothing says. A version this toolkit does not read is one line, exit 2.
(define (version-argument args)
  (define at (member "--fhir-version" args))
  (cond [(and at (pair? (cdr at)))
         (unless (release-of (cadr at))
           (eprintf "fhirpath: --fhir-version takes ~a (got ~a)\n" fhir-version-list (cadr at))
           (exit 2))
         (values (cadr at) (append (take args (- (length args) (length at))) (cddr at)))]
        [at (eprintf "fhirpath: --fhir-version needs a value\n") (exit 2)]
        [(member "--r4" args) (values "r4" args)]
        [(member "--r6" args) (values "r6" args)]
        [else (values "r5" args)]))

(define (usage [code 2])                             ; --help: stdout, exit 0
  ((if (zero? code) printf eprintf) "usage: raco fhirpath '<expression>' [resource.json] [--fhir-version 4.0.1|5.0.0|6.0.0-ballot4]   (R5 unless said; --r4, --r5, --r6 for short)\n       raco fhirpath --tck [r5|r4]\n       raco fhirpath --ucum-tck [-v]\n")
  (exit code))

(module+ main
  (define-values (fmt args) (format-flag (vector->list (current-command-line-arguments))))
  (current-format fmt)
  ;; an unreadable input file is a one-line error (exit 2), not a stack trace
  (let ([default (uncaught-exception-handler)])
    (uncaught-exception-handler
     (lambda (e)
       (cond [(exn:fail:filesystem? e)
              (define m (regexp-match #px"path: ([^\n]*)" (exn-message e)))
              (eprintf "fhirpath: cannot read ~a\n" (if m (cadr m) (exn-message e)))
              (exit 2)]
             [else (default e)]))))
  (cond
    [(ormap (lambda (a) (member a '("-h" "--help"))) args) (usage 0)]
    [(null? args) (usage)]
    [(equal? (car args) "--tck")
     (define v (if (pair? (cdr args)) (cadr args) "r5"))
     (unless (member v '("r4" "r5")) (usage))
     (dynamic-require `(submod ,(string->symbol (string-append "fhirpath/tests/run-" v)) main) #f)]
    [(equal? (car args) "--ucum-tck")
     (parameterize ([current-command-line-arguments (list->vector (cdr args))])
       (dynamic-require '(submod fhirpath/tests/run-ucum main) #f))]
    [(regexp-match? #rx"^-" (car args)) (usage)]
    [else
     (define-values (version rest) (version-argument args))
     (define positional (filter (lambda (a) (not (regexp-match? #rx"^--" a))) rest))
     (case (length positional)
       [(1) (evaluate (car positional) #f version)]
       [(2) (evaluate (car positional) (cadr positional) version)]
       [else (usage)])]))
