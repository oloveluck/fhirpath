#lang info

(define collection "fhirpath")
(define version "0.3")
(define pkg-desc "FHIRPath: a from-scratch, TCK-complete engine (parser, evaluator, UCUM quantities, precision-aware decimals and temporals) over the fhir typed node model, with raco fhirpath")
(define pkg-authors '(oloveluck))
(define license 'MIT)
(define deps '("base" "fhir" "ucum" "brag-lib" "br-parser-tools-lib"))
(define build-deps '("rackunit-lib" "scribble-lib" "racket-doc"))
(define scribblings '(("scribblings/fhirpath.scrbl" ())))
(define raco-commands '(("fhirpath" (submod fhirpath/cli main) "evaluate FHIRPath; run the official FHIRPath conformance suites" #f)))
(define test-omit-paths '("tests/vendor" "tests/inputs" "tests/inputs-r4" "scribblings" "tests/mutation.rkt" "tests/ceiling"))
