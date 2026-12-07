#lang racket/base

;;; descent-test.rkt — the parser in use (parser/descent.rkt, written by hand) reads exactly the
;;; published grammar (parser/grammar.rkt, brag's port of HL7's fhirpath.g4).
;;;
;;; For every text both are given the same tokens and must give one answer: the same AST (brag's
;;; tree lowered by ast.rkt's `lower`), or a refusal at the same token (the end of the text counted
;;; as one). The texts are tests/corpus.rkt's `parser-groups`: HL7's suites, the packages'
;;; expressions, generated expressions and each with one token changed, token soups, a number and
;;; the words that are operators and names, a type test and what follows it, every sequence of one
;;; or two tokens of each kind and of three of each kind the grammar tells apart.
;;; And reading a text, right or wrong, loads no brag grammar.
;;; (HL7's own grammar is asked of ANTLR in tests/antlr-test.rkt, over the same texts.)

(require rackunit racket/list racket/runtime-path
         (only-in "../parser/descent.rkt" descend-program refused? refused-at)
         (submod "../parser/parse.rkt" grammar)
         "corpus.rkt")

;; ---- one text, both ways ------------------------------------------------------------------------
;; one token of each kind the grammar tells apart after a text's last token, for asking brag
;; whether the text ran out
(define kind-tokens (map (lambda (k) (car (real-tokens-of k))) probe-kinds))

;; An Outcome is (list 'ok (listof AST)) | (list 'refused index) | 'no-tokens (the text holds
;; something that is no token, or nothing: neither parser is asked)
(define (tokens-of str) (with-handlers ([exn:fail? (lambda (_) #f)]) (real-tokens-of str)))
;; ours : (listof Token) -> Outcome   the parser in use
(define (ours toks)
  (define answer (descend-program toks))
  (if (refused? answer) (list 'refused (refused-at answer)) (list 'ok answer)))
;; published : (listof Token) -> Outcome   the parser brag builds from the published grammar
(define (published toks)
  (define at (brag-refused-at toks kind-tokens))
  (if at (list 'refused at) (list 'ok (brag-program toks))))

;; A Tally is (tally texts read disagreements)
(struct tally (texts read disagreements) #:transparent)
;; compare : (listof String) -> Tally
(define (compare texts)
  (for/fold ([t (tally 0 0 '())]) ([s (in-list (remove-duplicates texts))])
    (define toks (tokens-of s))
    (cond
      [(or (not toks) (null? toks)) t]
      [else
       (define production (ours toks))
       (define reference (published toks))
       (tally (add1 (tally-texts t))
              (+ (tally-read t) (if (eq? (car production) 'ok) 1 0))
              (if (equal? production reference) (tally-disagreements t)
                  (cons (list s production reference) (tally-disagreements t))))])))

(define (report label t)
  (printf "  ~a: ~a texts, ~a read, ~a refused, ~a disagreements with the published grammar\n"
          label (tally-texts t) (tally-read t) (- (tally-texts t) (tally-read t)) (length (tally-disagreements t)))
  (for ([d (in-list (take (tally-disagreements t) (min 5 (length (tally-disagreements t)))))])
    (printf "    ~s\n      the parser  ~s\n      the grammar ~s\n" (car d) (cadr d) (caddr d)))
  (check-equal? (tally-disagreements t) '() label))

;; ---- the groups -----------------------------------------------------------------------------------
(define tallies
  (for/list ([g (in-list parser-groups)] #:unless (null? (cdr g)))
    (define t (compare (cdr g)))
    (report (car g) t)
    (cons (car g) t)))
(define (tally-of label) (cdr (assoc label tallies)))
(check-true (> (tally-read (tally-of "HL7 suites")) 1000))
(cond
  [(null? package-texts) (printf "  packages: fhir-spec not installed, skipped\n")]
  [else
   (define packages (tally-of "packages"))
   (check-true (> (tally-texts packages) 2000))
   (check-equal? (tally-read packages) (tally-texts packages) "every published expression is read")])
(check-true (> (tally-read (tally-of "generated expressions")) 1000) "the generator writes mostly FHIRPath")
(let ([mutants (tally-of "generated expressions, one token changed")])
  (check-true (> (- (tally-texts mutants) (tally-read mutants)) 500) "most changed expressions are refused"))
(check-true (> (tally-read (tally-of "a number and the words that are operators and names")) 400) "many of them are FHIRPath")
(check-true (> (tally-read (tally-of "a type test and what follows it")) 400) "many of them are FHIRPath")
(check-equal? (tally-texts (tally-of (format "every sequence of one or two tokens of ~a kinds" (length kinds))))
              (+ (length kinds) (expt (length kinds) 2)))
(check-equal? (tally-texts (tally-of (format "every sequence of three tokens of ~a kinds" (length told-apart))))
              (expt (length told-apart) 3))
(printf "  in all: ~a texts, ~a read, ~a disagreements\n"
        (for/sum ([t (in-list tallies)]) (tally-texts (cdr t)))
        (for/sum ([t (in-list tallies)]) (tally-read (cdr t)))
        (for/sum ([t (in-list tallies)]) (length (tally-disagreements (cdr t)))))

;; ---- nothing loads the published grammar to read a text ----------------------------------------------
(define-runtime-path parse-module "../parser/parse.rkt")
(define-runtime-path grammar-module "../parser/grammar.rkt")
(parameterize ([current-namespace (make-base-empty-namespace)])
  (define parse (dynamic-require parse-module 'parse-fhirpath-program))
  (for ([text (in-list '("Patient.name.given" "5 is" "a.where(" "a ) b" "x.sort(5 desc)" "a is T.f() + 1" "5 mg"))])
    (with-handlers ([exn:fail? void]) (parse text)))
  (check-false (module-declared? grammar-module #f) "reading a text, right or wrong, loads no brag grammar"))
