#lang racket/base

;;; weight-test.rkt — `weight()` (weight.rkt has the rule): the item weight of a Coding from its own
;;; extension, from the form given as %questionnaire, from its code system; and the scoring
;;; expression the Structured Data Capture guide's PHQ-9 form writes.

(module+ test
  (require rackunit racket/list
           fhir/r4/schemas fhir/data-source
           (only-in fhir/serialize/from-json from-json)
           (only-in fhir/result/result ok-value)
           "../parser/parse.rkt" "../eval.rkt" "../render.rkt")
  (define (node j) (ok-value (from-json j #:lenient? #t)))
  (define weight-url "http://hl7.org/fhir/StructureDefinition/itemWeight")
  (define (weighted n) (list (hasheq 'url weight-url 'valueDecimal n)))
  (define (coding code . more) (apply hash-set* (hasheq 'system "http://example.org/cs" 'code code) more))
  (define form
    (hasheq 'resourceType "Questionnaire" 'status "active"
            'item (for/list ([id (in-list '("q1" "q2" "q3"))])
                    (hasheq 'linkId id 'type "choice"
                            'answerOption (list (hasheq 'valueCoding (coding "never") 'extension (weighted 0))
                                                (hasheq 'valueCoding (coding "often") 'extension (weighted 2))
                                                (hasheq 'valueCoding (coding "always") 'extension (weighted 3)))))))
  (define (response . codes)
    (hasheq 'resourceType "QuestionnaireResponse" 'status "completed"
            'item (for/list ([id (in-list '("q1" "q2" "q3"))] [c (in-list codes)])
                    (hasheq 'linkId id 'answer (list (hasheq 'valueCoding c))))))
  (define (ask text resource #:form [f form])
    (map item->json
         (eval-fhirpath (parse-fhirpath text) (list (node resource))
                        #:externals (if f (hash "questionnaire" (list (node f))) (hash)))))

  (test-case "a score is the sum of the answers' weights, read from the form"
    (check-equal? (ask "item.answer.value.weight()" (response (coding "often") (coding "always") (coding "never"))) '(2 3 0))
    (check-equal? (ask "item.answer.value.weight().sum()" (response (coding "often") (coding "always") (coding "never"))) '(5))
    (check-equal? (ask "item.answer.value.weight().aggregate($this + $total, 0)" (response (coding "often") (coding "often") (coding "often"))) '(6)))

  (test-case "the answer's own extension comes first"
    (check-equal? (ask "item.answer.value.weight()" (response (coding "often" 'extension (weighted 9)) (coding "never") (coding "never"))) '(9 0 0)))

  (test-case "no weight stated: nothing; a value that is no code: nothing"
    (define cs (hasheq 'resourceType "CodeSystem" 'url "http://example.org/cs" 'status "active" 'content "complete"
                       'concept (list (hasheq 'code "sometimes"))))
    (parameterize ([current-data-source (resources->data-source (list cs))])
      (check-equal? (ask "item.answer.value.weight()" (response (coding "sometimes") (coding "often") (coding "never"))) '(2 0)))
    (check-equal? (ask "status.weight()" (response (coding "never"))) '())
    (check-equal? (ask "item.linkId.weight()" (response (coding "never"))) '()))

  (test-case "the code system's property, when the form states none"
    (define cs
      (hasheq 'resourceType "CodeSystem" 'url "http://example.org/cs" 'status "active" 'content "complete"
              'property (list (hasheq 'code "itemWeight" 'type "decimal" 'uri "http://hl7.org/fhir/concept-properties#itemWeight"))
              'concept (list (hasheq 'code "never" 'property (list (hasheq 'code "itemWeight" 'valueDecimal 0)))
                             (hasheq 'code "often" 'property (list (hasheq 'code "itemWeight" 'valueDecimal 1.5))))))
    (parameterize ([current-data-source (resources->data-source (list cs))])
      (check-equal? (ask "item.answer.value.weight()" (response (coding "often") (coding "never")) #:form #f) '(1.5 0))))

  (test-case "a code system that is not at hand fails the expression, as the guide asks"
    (check-exn #rx"weight[(][)]: the code system http://example.org/cs is not at hand"
               (lambda () (ask "item.answer.value.weight()" (response (coding "often")) #:form #f))))

  (test-case "one coding, two weights in the form: said"
    (define two
      (hasheq 'resourceType "Questionnaire" 'status "active"
              'item (list (hasheq 'linkId "q1" 'type "choice" 'answerOption (list (hasheq 'valueCoding (coding "often") 'extension (weighted 1))))
                          (hasheq 'linkId "q2" 'type "choice" 'answerOption (list (hasheq 'valueCoding (coding "often") 'extension (weighted 2)))))))
    (check-exn #rx"several weights [(]1, 2[)]"
               (lambda () (ask "item.answer.value.weight()" (response (coding "often")) #:form two)))))
