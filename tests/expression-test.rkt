#lang racket/base

;;; expression-test.rkt — FHIRPath asked through FHIR's Expression datatype (fhir/expression): the
;;; foundation finds this package by the language's name, and the answers are the engine's own.

(require rackunit racket/list
         fhir/r5/schemas fhir/expression fhir/context
         (only-in fhir/data-source empty-data-source)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok-value)
         (only-in "../parser/parse.rkt" parse-fhirpath)
         (only-in "../eval.rkt" eval-fhirpath)
         (only-in "../render.rkt" item->fhir-json))

(define patient
  (hasheq 'resourceType "Patient" 'id "p1" 'active #t 'birthDate "1980-02-28"
          'name (list (hasheq 'use "official" 'family "Chalmers" 'given (list "Peter" "James"))
                      (hasheq 'use "usual" 'given (list "Jim")))))
(define (fp text) (hasheq 'language "text/fhirpath" 'expression text))
(define ctx (make-context #:data empty-data-source #:focus patient
                          #:variables (hash "limit" 2 "names" (list "Jim" "Peter")
                                            "other" (hasheq 'resourceType "Patient" 'id "p2"))))
(define (ask text [c ctx]) (prepare-expression (fp text) no-scope c))

;; nothing of this package is required above but the test's own oracle: the foundation loaded the
;; evaluator by the language's name
(check-equal? (expression-json (ask "name.where(use = 'official').given") ctx) '("Peter" "James"))

;; the same items as the engine gives for the same text over the same resource
(define node (ok-value (from-json patient #:lenient? #t)))
(for ([text (in-list '("name.given" "birthDate" "name.count() > 1" "active" "name.where(use = 'x')"
                       "id" "name.first().family & '!'" "(1 | 2 | 3).count()"))])
  (check-equal? (expression-json (ask text) ctx)
                (map item->fhir-json (eval-fhirpath (parse-fhirpath text) (list node) #:strict? #f))
                text))
(check-equal? (expression-json (ask "birthDate") ctx) '("1980-02-28"))

;; the Context's variables are %names: a value, a list, FHIR JSON; the focus is %resource
(check-equal? (expression-json (ask "name.given.where($this in %names)") ctx) '("Peter" "Jim"))
(check-equal? (expression-json (ask "name.count() = %limit") ctx) '(#t))
(check-equal? (expression-json (ask "%other.id") ctx) '("p2"))
(check-equal? (expression-json (ask "%resource.id") ctx) '("p1"))
(check-equal? (expression-json (ask "%context.id") ctx) '("p1"))
;; … unless the holder gives another
(check-equal? (expression-json (ask "%resource.id")
                               (context-with ctx #:variables (hash "resource" (hasheq 'resourceType "Patient" 'id "q"))))
              '("q"))

;; truth: one Boolean is its value, one other item is true, none or several is not
(check-true (expression-true? (ask "active") ctx))
(check-false (expression-true? (ask "active.not()") ctx))
(check-true (expression-true? (ask "id") ctx))
(check-false (expression-true? (ask "name.given") ctx))
(check-false (expression-true? (ask "deceased") ctx))

;; one preparation, many evaluations: another focus is another evaluation
(define p (ask "name.given.first()"))
(check-equal? (expression-json p ctx) '("Peter"))
(check-equal? (expression-json p (context-with ctx #:focus (hasheq 'resourceType "Patient" 'name (list (hasheq 'given (list "Ann"))))))
              '("Ann"))
;; no focus: an expression that reads none still answers
(check-equal? (expression-json (ask "1 + 2") (make-context #:data empty-data-source)) '(3))

;; a text that is not FHIRPath is refused when prepared, with the parser's own words
(define refused
  (with-handlers ([exn:fail:expression? values]) (ask "name.where(") #f))
(check-equal? (exn:fail:expression-kind refused) 'not-compiled)
(check-regexp-match #rx"ends after" (exn-message refused))
(check-equal? (exn:fail:expression-language refused) "text/fhirpath")
