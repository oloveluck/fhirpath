#lang racket/base

;;; expression.rkt — FHIRPath as a language of FHIR's Expression datatype (fhir/expression):
;;; `text/fhirpath`. Requiring this module registers the evaluator; the foundation loads it by name
;;; the first time an Expression in that language is asked.
;;;
;;; Prepared: the text parsed once and made a procedure (`fhirpath-procedure`, read leniently, as a
;;; constraint is). Run for a Context:
;;;   - the input is the Context's focus: a typed node, FHIR JSON (read leniently by the types the
;;;     program has loaded), a list of either, or nothing;
;;;   - `%name` reads the Context's variables, each a value or a list of them, FHIR JSON read the
;;;     same way; `%resource`, `%rootResource` and `%context` are the focus unless given.
;;; A Value is a FHIRPath collection. Its truth is FHIRPath's reading of a collection where a
;;; Boolean is expected: one Boolean is its value, one other item is true, none or several is not.
;;; As FHIR JSON each item is its JSON (a date as FHIR writes it).
;;; `memberOf()` and `%terminologies` need a terminology service among the variables; none is
;;; made here yet. `weight()` reads the form given as `%questionnaire` and, for a code system, the
;;; Context's content (set as `current-data-source` while the expression runs).

(require racket/list
         (only-in fhir/core/r4/codes code:expression-language)   ; generated from the core package
         fhir/expression fhir/context
         (only-in fhir/data-source data-source? current-data-source)
         (only-in fhir/model/node fhir?)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value)
         (only-in "parser/parse.rkt" parse-fhirpath)
         (only-in "eval.rkt" fhirpath-procedure)
         (only-in "value.rkt" item->system)
         (only-in "render.rkt" item->fhir-json))

(provide fhirpath-evaluator)

;; items-of : Any -> Coll   a focus or a variable's value as FHIRPath items
(define (items-of v)
  (cond [(not v) '()]
        [(list? v) (append-map items-of v)]
        [(hash? v) (let ([r (from-json v #:lenient? #t)]) (if (ok? r) (list (ok-value r)) '()))]
        [else (list v)]))

;; focus-items : Context -> Coll   the focus read once an evaluation
(define (focus-items ctx)
  (define focus (context-focus ctx))
  (if (fhir? focus)
      (list focus)
      (let ([kept (context-memo! ctx 'fhirpath/focus (lambda () (cons focus (items-of focus))))])
        (if (eq? (car kept) focus) (cdr kept) (items-of focus)))))

;; externals : Context Coll -> (hash name -> Coll)
(define (externals ctx roots)
  (define given
    (context-memo! ctx 'fhirpath/variables
                   (lambda () (for/hash ([(k v) (in-hash (context-variables ctx))]) (values k (items-of v))))))
  (for/fold ([h given]) ([k (in-list '("resource" "rootResource" "context"))] #:unless (hash-has-key? h k))
    (hash-set h k roots)))

(define (prepare _language expression _scope _ctx)
  (define text (hash-ref expression 'expression #f))
  (unless (string? text) (expression-error 'not-compiled expression "the expression has no text"))
  (define ast
    (with-handlers ([exn:fail? (lambda (e) (expression-error 'not-compiled expression "~a" (exn-message e)))])
      (parse-fhirpath text)))
  (define run (fhirpath-procedure ast 'lenient))
  (lambda (ctx)
    (define roots (focus-items ctx))
    ;; what a function looks up by canonical (weight()'s code system) is read where the Context
    ;; says definitions are
    (define content (context-content ctx))
    (if (data-source? content)
        (parameterize ([current-data-source content]) (run roots (externals ctx roots)))
        (run roots (externals ctx roots)))))

;; truth : Coll -> Boolean
(define (truth items)
  (and (pair? items) (null? (cdr items))
       (let ([s (item->system (car items))]) (if (boolean? s) s #t))))

(define fhirpath-evaluator (evaluator prepare truth (lambda (items) (map item->fhir-json items))))
(register-evaluator! (list (code:expression-language "text/fhirpath")) fhirpath-evaluator)
