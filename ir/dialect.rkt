#lang racket/base

;;; ir/dialect.rkt — FHIRPath as a dialect of the IR's text: `#lang fhir/ir fhirpath`
;;; (fhir/ir/lang/dialect; docs/core-ir.md 3.6).
;;;
;;; A FHIRPath program is an expr-program over FHIRPath's registers, held to what ir.rkt holds a
;;; lowered program to: FHIRPath's dialect (its truth rule, the operands that are literals), every
;;; operation implemented for the default back end, every step to the type it names
;;; (fhir/ir/schema-check). Slots are checked when written and given when it runs (ir/address).
;;; It runs over one resource (a Bundle is one): the focus and the root that resource, on ir-closure
;;; (the default), ir-tree or ir-chez; its answer is the collection as JSON (render.rkt `item->json`).
;;; The FHIR release is the unit's (R5 when it names none and the process has loaded none).

(require racket/match
         fhir/ir/ast fhir/ir/backend
         (only-in fhir/ir/check verify)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in (submod fhir/ir/address unchecked) address-program)
         (only-in fhir/ir/lang/dialect ir-dialect)
         (only-in fhir/release release-named release-in-force release-name load-release-types!)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value err-error)
         "catalogue.rkt"
         (only-in "../ir.rkt")                    ; the back ends registered
         (only-in "../environment.rkt" make-env)
         (only-in "../render.rkt" item->json))

(provide dialect)

;; prepare! : Symbol|#f -> Void   the release's types (one release to a process)
(define (prepare! r)
  (define now (release-in-force))
  (define want (and r (release-named (symbol->string r) #:who 'fhir/ir)))
  (cond [(and now want (not (equal? (release-name now) (release-name want))))
         (raise-user-error 'fhir/ir "the program is for FHIR ~a, and this process reads FHIR ~a (one release to a process)"
                           (release-name want) (release-name now))]
        [now (void)]
        [else (load-release-types! (or want (release-named "R5")))]))

;; problems : Program -> (listof Problem)
(define (problems p)
  (verify p #:dialect fhirpath-dialect #:backend 'ir-closure #:step-check fhir-step-problem))

;; run : Program Symbol JSON -> JSON   the program over the resource, its items as JSON
(define (run p backend json)
  (define r (from-json json #:lenient? #t))
  (unless (ok? r) (raise-user-error 'fhir/ir "the input is no FHIR resource: ~a" (err-error r)))
  (define node (ok-value r))
  (define-values (c _by) (compile-program p backend))
  (map item->json ((compiled-direct c) (list node) (make-env (list node)))))

(define dialect
  (ir-dialect 'fhirpath '(expr-program) 'R5 prepare! problems address-program '(ir-closure ir-tree ir-chez) run))
