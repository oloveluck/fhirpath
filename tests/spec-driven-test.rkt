#lang racket/base

;;; tests/spec-driven-test.rkt — the family's first rule (the fhir repository's CLAUDE.md, "The rule:
;;; everything is spec driven"), held for the modules where FHIRPath meets FHIR: what FHIR states
;;; (subsumption outcomes, expression languages, concept properties, extensions) is named through
;;; what the fhir package generates from the core packages (fhir/core/r4, fhir/core/r5), none typed
;;; as text. Each exception is named with its reason.

(module+ test
  (require rackunit fhir/kernel/spec-driven (prefix-in core: fhir/core/r5/codes))
  (define resource "the name of FHIRPath's %resource")
  (define (held file allowed)
    (test-case file
      (check-equal? (literal-problems (collection-file-path file "fhirpath") #:code-sets core:code-sets
                                      #:allowed allowed)
                    '())))
  (held "functions.rkt"
        `(("resource" . ,resource)
          ("0" . "a text toBoolean() reads as false, and a digit written before another")))
  (held "weight.rkt"
        '(("http://hl7.org/fhir/5.0/StructureDefinition/extension-ValueSet.expansion.contains.property"
           . "a cross-version extension: FHIR makes its url from R5's element path, and no package defines it")
          ("value" . "the name of a property's value part")))
  (held "environment.rkt"
        `(("http://hl7.org/fhir/ValueSet/" . "FHIR's %vs- constants: FHIRPath's binding to FHIR makes the url so")
          ("http://hl7.org/fhir/StructureDefinition/" . "FHIR's %ext- constants: FHIRPath's binding to FHIR makes the url so")
          ("resource" . ,resource)))
  (held "expression.rkt" `(("resource" . ,resource)))
  (held "workspace.rkt"
        `(("resource" . ,resource) ("fhirpath" . "the name of the workspace language")
          ("value" . "the prefix of a value[x] key"))))
