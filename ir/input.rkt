#lang racket/base

;;; ir/input.rkt — FHIRPath's data as the Core IR's Input protocol (fhir/ir/input): typed nodes.
;;;
;;; The protocol `fhir-node` reads what navigate.rkt reads: a node's field by its key, a held
;;; value as items, a primitive's value, a primitive element's id and extensions (the `_key`
;;; sibling a lenient read folds into the primitive), a resource's type. Its `step` makes, once
;;; per IR Step, the procedure that navigates a collection:
;;;   (step-dyn n), (step-field n _)   navigate.rkt's `navigator` for n (its inline cache of the
;;;                                    plan for the last type met), as the closure compiler steps
;;;   (step-choice n T keys)           a node of type T that does not hold n: its member keys read
;;;                                    in order; anything else navigated by n, as (step-dyn n)
;;;   (step-children)                  children(): every node's children in its definition's order
;;;   (step-descendants)               descendants()
;;; FHIRPATH_EXPERIMENT_OFF=STEP_CACHE makes a step navigate.rkt's `navigate` (no inline cache), as
;;; it does for the closure compiler.

(require racket/list racket/match
         fhir/ir/input fhir/ir/ast
         (only-in fhir/model/node fhir? fhir-type)
         (only-in (submod fhir/model/node unchecked) fhir-ref)
         (only-in fhir/model/base primitive-type? element-extension element-id)
         (only-in (submod "../value.rkt" unchecked) item->system)
         (only-in (submod "../navigate.rkt" unchecked) navigate navigator navigator/item node-children field-values field-raw no-field listify)
         (submod "../functions.rkt" unchecked))

(provide fhir-node-protocol item-step)

(define step-cache-off?
  (and (member "STEP_CACHE" (regexp-split #rx"," (or (getenv "FHIRPATH_EXPERIMENT_OFF") ""))) #t))

;; field : Item Key -> Value | absent
(define (field item key)
  (if (fhir? item)
      (let ([v (fhir-ref item key no-field)]) (if (eq? v no-field) absent v))
      absent))

;; primitive-value : Item -> Any | absent
(define (primitive-value item) (if (primitive-type? item) (item->system item) absent))

;; sibling : Item Key -> Value | absent   a primitive element's id and extensions, as `_key` holds them
(define (sibling item key)
  (define v (field item key))
  (cond [(absent? v) absent]
        [else (for/list ([x (in-list (listify v))] #:when (primitive-type? x))
                (hasheq 'id (element-id x) 'extension (element-extension x)))]))

;; resource-type : Item -> Symbol | #f
(define (resource-type item) (and (fhir? item) (fhir-type item)))

;; descendants : Coll -> Coll   functions.rkt's descendants(), the one definition
(define descendants-proc (fn-proc (function-entry 'descendants)))

;; step : Step -> (Coll -> Coll)
(define (step s)
  (match s
    [(or (step-dyn name) (step-field name _ _))
     (if step-cache-off? (lambda (coll) (navigate coll name)) (navigator name))]
    [(step-choice name type keys)
     (define other (if step-cache-off? (lambda (coll) (navigate coll name)) (navigator name)))
     (define (one item)
       (cond [(and (fhir? item) (eq? (fhir-type item) type) (eq? (fhir-ref item name no-field) no-field))
              (if (and (pair? keys) (null? (cdr keys)))
                  (field-values item (car keys))
                  (append-map (lambda (k) (field-values item k)) keys))]
             [else (other (list item))]))
     (lambda (coll)
       (cond [(null? coll) '()]
             [(null? (cdr coll)) (one (car coll))]
             [else (append-map one coll)]))]
    [(step-children) (lambda (coll) (append-map node-children coll))]
    [(step-descendants) (lambda (coll) (descendants-proc coll '() #f #f))]))

;; item-step : Step -> (Item -> R) | #f   the same step of ONE item, its answer as the node holds it
;; (navigate.rkt's R: a Coll, or one item standing for the collection of it): what `step` answers
;; for (list item), without the list. #f for a step that has no such form (children, descendants;
;; every step with the step cache off). ir/closure.rkt's unboxed mode walks a path with it.
(define (item-step s)
  (match s
    [_ #:when step-cache-off? #f]
    [(or (step-dyn name) (step-field name _ _)) (navigator/item name)]
    [(step-choice name type keys)
     (define other (navigator/item name))
     (define one-key (and (pair? keys) (null? (cdr keys)) (car keys)))
     (lambda (item)
       (cond [(and (fhir? item) (eq? (fhir-type item) type) (eq? (fhir-ref item name no-field) no-field))
              (if one-key
                  (field-raw item one-key)
                  (append-map (lambda (k) (field-values item k)) keys))]
             [else (other item)]))]
    [_ #f]))

;; fhir-node-protocol : InputProtocol
(define fhir-node-protocol
  (input-protocol 'fhir-node field listify primitive-value sibling resource-type step))
(register-input-protocol! fhir-node-protocol)

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fhir/model/node fhir))
  (define obs (fhir 'Observation (hasheq 'status "final" 'valueString "x")))
  (define pat (fhir 'Patient (hasheq 'active #t 'deceasedBoolean #f)))
  ;; a node of another type whose own choice element of the same name holds a member the step's
  ;; type does not list: navigated by name, not through the step's keys
  (define ext (fhir 'Extension (hasheq 'url "u" 'valueUri "x")))
  ;; each step navigates as navigate.rkt does, whatever types it meets
  (define (answer f) (with-handlers ([exn:fail? exn-message]) (f)))
  (for ([s (list (step-dyn 'status) (step-field 'status #f 'Observation) (step-dyn 'value)
                 (step-choice 'value 'Observation '(valueQuantity valueString)) (step-choice 'deceased 'Patient '(deceasedBoolean))
                 (step-dyn 'Patient) (step-dyn 'Resource))])
    (define nav (step s))
    (define name (match s [(step-dyn n) n] [(step-field n _ _) n] [(step-choice n _ _) n]))
    (for ([coll (list (list obs) (list pat) (list obs pat obs) (list ext) (list obs ext) '() (list "text" 7))])
      (check-equal? (answer (lambda () (nav coll))) (answer (lambda () (navigate coll name))) (format "~s over ~s" s coll))))
  ;; the item step is the step of (list item), unboxed
  (for* ([s (list (step-dyn 'status) (step-field 'status #f 'Observation) (step-dyn 'value)
                  (step-choice 'value 'Observation '(valueQuantity valueString)) (step-choice 'deceased 'Patient '(deceasedBoolean))
                  (step-dyn 'Patient) (step-dyn 'Resource))]
         [item (list obs pat ext "text" 7 #f)])
    (check-equal? (answer (lambda () (listify ((item-step s) item)))) (answer (lambda () ((step s) (list item)))) (format "~s of ~s" s item)))
  (check-false (item-step (step-children)))
  (check-equal? ((step (step-children)) (list obs)) (append-map node-children (list obs)))
  (check-equal? ((step (step-children)) (list obs pat)) (append (node-children obs) (node-children pat)) "the items' children in order")
  (check-equal? ((step (step-descendants)) (list obs)) (descendants-proc (list obs) '() #f #f))
  (check-equal? (field obs 'status) "final")
  (check-true (absent? (field obs 'subject)))
  (check-equal? (resource-type obs) 'Observation))
