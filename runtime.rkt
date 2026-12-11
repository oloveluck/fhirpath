#lang racket/base

;;; runtime.rkt — what the evaluators share at run time: a literal's value, the type operators,
;;; the indexer's index, an instance selector over its input. eval.rkt's tree walker and closure
;;; compiler and the IR's back ends (ir/tree.rkt, ir/closure.rkt) use these one definitions, so
;;; the four cannot differ in them. Moved from eval.rkt unchanged.

(require (submod "error.rkt" unchecked)
         "parser/ast.rkt"
         (only-in (submod "environment.rkt" unchecked) env-clone-vars)
         (only-in (submod "value.rkt" unchecked) item->system fp-long)
         (only-in (submod "types.rkt" unchecked) item-is? item-of-type? known-type? item-is-tester item-of-type-tester)
         (only-in (submod "decimal.rkt" unchecked) parse-decimal integer->decimal)
         (only-in (submod "quantity.rkt" unchecked) make-quantity)
         (only-in (submod "temporal-ops.rkt" unchecked) parse-fp-date parse-fp-datetime parse-fp-time calendar-problem)
         (only-in "selector.rkt" new-instance))

;; Not contracted: the package's evaluators are its only callers.
(provide lit->coll eval-typeop eval-typeop/fast item->system-1 index-of-coll new-instance*)

;; new-instance* : Symbol (listof (cons name (Coll Env -> Coll))) Coll Env -> Coll   an instance
;; selector over the input, each element's value by its evaluator
(define (new-instance* type elements coll e)
  (cond [(null? coll) '()]
        [(pair? (cdr coll))
         (fp-error 'execution (format "~a { … } over ~a items: an instance is made from one" type (length coll)))]
        [else
         (new-instance type (for/list ([el (in-list elements)])
                              (cons (car el) ((cdr el) coll (env-clone-vars e)))))]))

;; is/as as operators: `expr is Type` -> boolean ; `expr as Type` -> filtered
;; eval-typeop/fast : the same, a node's answer remembered by its type (types.rkt node-tester)
(define (eval-typeop op coll type)
  (typeop op coll type (lambda (t) (lambda (x) (item-is? x t))) (lambda (t) (lambda (x) (item-of-type? x t)))))
(define (eval-typeop/fast op coll type) (typeop op coll type item-is-tester item-of-type-tester))
;; typeop : Symbol Coll Symbol (Symbol -> Item -> Boolean) (Symbol -> Item -> Boolean) -> Coll
(define (typeop op coll type is-tester of-type-tester)
  (case op
    [(is) (cond [(null? coll) '()]
                [(not (null? (cdr coll))) (fp-error 'execution "is on multiple items")]
                [(known-type? type) (list ((is-tester type) (car coll)))]
                [else (list #f)])]                                  ; unresolvable type -> false
    [(as) (unless (known-type? type) (fp-error 'semantic (format "unknown type ~a" type)))
          (filter (of-type-tester type) coll)]))

(define (item->system-1 coll)
  (cond [(null? coll) 'empty] [(null? (cdr coll)) (item->system (car coll))]
        [else (fp-error 'execution "expected a singleton index")]))

;; lit->coll : LiteralValue -> Coll   a literal's value. A decimal, a quantity and a temporal are
;; read from their lexemes once per literal (by identity: the AST is shared), not per evaluation; a
;; literal that is an error (@1940-02-30) is not remembered and raises each time.
(define (lit->coll v)
  (cond
    [(eq? v 'empty) '()]
    [(or (exact-integer? v) (boolean? v) (string? v)) (list v)]
    [(long-lit? v) (list (fp-long (string->number (long-lit-digits v))))]
    [(hash-ref literal-values v #f) => values]
    [else (define coll (read-literal v))
          (hash-set! literal-values v coll)
          coll]))
(define literal-values (make-weak-hasheq))

;; read-literal : dec-lit | qty-lit | date-lit | datetime-lit | time-lit | Any -> Coll
(define (read-literal v)
  (cond
    [(dec-lit? v) (list (parse-decimal (dec-lit-lexeme v)))]
    [(qty-lit? v) (list (make-quantity (num->dec (qty-lit-number v)) (qty-lit-unit v)))]
    [(date-lit? v) (calendar-checked (parse-fp-date (date-lit-str v)) (date-lit-str v))]
    [(datetime-lit? v) (calendar-checked (parse-fp-datetime (datetime-lit-str v)) (datetime-lit-str v))]
    [(time-lit? v) (let ([m (parse-fp-time (time-lit-str v))]) (if m (list m) '()))]
    [else (list v)]))

;; calendar-checked : moment|#f string -> (listof moment)   a literal naming a day its month lacks
;; (@1940-02-30) is an error, not an empty collection
(define (calendar-checked m text)
  (cond [(calendar-problem m)
         => (lambda (why) (fp-error 'semantic (format "@~a names no day: ~a" text why)))]
        [m (list m)]
        [else '()]))

(define (num->dec n) (if (dec-lit? n) (parse-decimal (dec-lit-lexeme n)) (integer->decimal n)))

;; index-of-coll : Coll Coll -> Coll   `t[i]`: the item at the index, none when there is none
(define (index-of-coll t ic)
  (define iv (item->system-1 ic))
  (if (and (exact-integer? iv) (>= iv 0) (< iv (length t))) (list (list-ref t iv)) '()))
