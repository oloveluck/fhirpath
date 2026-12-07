#lang racket/base

;;; lexer-test.rkt — the tokenizer in use (parser/lexer.rkt, written by hand) makes exactly the
;;; tokens the published token rules define (parser/lexer-rules.rkt, a lexer generated from them).
;;;
;;; For every text the two must give one answer: the same tokens — type, value, line, column,
;;; position and span of each (the rules' skipped tokens, white space and comments, left out) — or
;;; the same lex error, word for word, at the same place. Texts (tests/corpus.rkt's
;;; `lexical-groups`): everything the parser's tests ask about (HL7's suites, the packages'
;;; expressions, generated expressions, changed ones, soups, sequences of tokens), EVERY string of
;;; up to four characters over one character of each kind the rules tell apart, and pieces of
;;; tokens run together at random.
;;; And reading a text, right or wrong, loads neither the rules' lexer nor the lexer generator.

(require rackunit racket/list racket/runtime-path
         (only-in brag/support token-struct? token-struct-type token-struct-val token-struct-offset token-struct-line
                  token-struct-column token-struct-span token-struct-skip?)
         (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic-message diagnostic-phase
                  diagnostic-loc loc-line loc-column loc-position loc-span)
         (prefix-in rules: "../parser/lexer-rules.rkt")
         "../parser/lexer.rkt" "../parser/token.rkt"
         "corpus.rkt")

;; An Answer is (cons 'tokens (listof (list type val offset line column span)))
;;            | (list 'error phase message line column position span)
(define (failure e)
  (define d (exn:fail:diagnostic-diagnostic e))
  (define at (diagnostic-loc d))
  (list 'error (diagnostic-phase d) (diagnostic-message d)
        (and at (loc-line at)) (and at (loc-column at)) (and at (loc-position at)) (and at (loc-span at))))
;; by-hand : String -> Answer   the tokenizer in use
(define (by-hand text)
  (with-handlers ([exn:fail:diagnostic? failure])
    (cons 'tokens
          (for/list ([t (in-list (tokenize text))])
            (list (tok-type t) (tok-val t) (tok-offset t) (tok-line t) (tok-column t) (tok-span t))))))
;; by-rule : String -> Answer   the lexer generated from the published rules
(define (by-rule text)
  (with-handlers ([exn:fail:diagnostic? failure])
    (define next (rules:tokenize (open-input-string text)))
    (cons 'tokens
          (let loop ()
            (define t (next))
            (cond [(void? t) '()]
                  [(token-struct-skip? t) (loop)]
                  [else (cons (list (token-struct-type t) (token-struct-val t) (token-struct-offset t) (token-struct-line t)
                                    (token-struct-column t) (token-struct-span t))
                              (loop))])))))

;; A Tally is (tally texts tokenized disagreements): how many texts, how many of them are tokens
;; throughout, and the texts on which the two differ (a few kept to show)
(struct tally (texts tokenized differing shown) #:transparent)
(define (compare texts)
  (define seen (make-hash))
  (for/fold ([t (tally 0 0 0 '())]) ([s (in-list texts)] #:unless (hash-ref seen s #f))
    (hash-set! seen s #t)
    (define hand (by-hand s))
    (define rule (by-rule s))
    (tally (add1 (tally-texts t))
           (+ (tally-tokenized t) (if (eq? (car hand) 'tokens) 1 0))
           (+ (tally-differing t) (if (equal? hand rule) 0 1))
           (if (or (equal? hand rule) (>= (length (tally-shown t)) 5)) (tally-shown t) (cons (list s hand rule) (tally-shown t))))))

(define tallies
  (for/list ([g (in-list lexical-groups)] #:unless (null? (cdr g)))
    (define t (compare (cdr g)))
    (printf "  ~a: ~a texts, ~a tokens throughout, ~a not, ~a on which the tokenizer and the rules differ\n"
            (car g) (tally-texts t) (tally-tokenized t) (- (tally-texts t) (tally-tokenized t)) (tally-differing t))
    (for ([d (in-list (reverse (tally-shown t)))])
      (printf "    ~s\n      the tokenizer ~s\n      the rules     ~s\n" (car d) (cadr d) (caddr d)))
    (test-case (car g) (check-equal? (tally-differing t) 0))
    t))
(printf "  in all: ~a texts, ~a tokens throughout, ~a differ\n"
        (for/sum ([t (in-list tallies)]) (tally-texts t))
        (for/sum ([t (in-list tallies)]) (tally-tokenized t))
        (for/sum ([t (in-list tallies)]) (tally-differing t)))
(test-case "the groups are what they are said to be"
  (check-true (> (for/sum ([t (in-list tallies)]) (tally-texts t)) 780000))
  (check-equal? (tally-texts (last (drop-right tallies 1)))
                (for/sum ([k (in-range 1 5)]) (expt (length alphabet) k))
                "every string of up to four characters")
  ;; both answers occur, in plenty: tokens and errors
  (check-true (> (tally-tokenized (last tallies)) 2000))
  (check-true (> (- (tally-texts (last tallies)) (tally-tokenized (last tallies))) 2000)))

;; ---- nothing loads the rules' lexer, or a lexer generator, to read a text --------------------------------
(define-runtime-path parse-module "../parser/parse.rkt")
(define-runtime-path rules-module "../parser/lexer-rules.rkt")
(test-case "reading a text loads neither the rules' lexer nor a lexer generator"
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (define parse (dynamic-require parse-module 'parse-fhirpath-program))
    (for ([text (in-list '("Patient.name.given" "'a' & @2014-01 + 5 days" "5 is" "a.where(" "## x" "'abc" "5 mg" "\"a\""))])
      (with-handlers ([exn:fail? void]) (parse text)))
    (check-false (module-declared? rules-module #f) "the rules' lexer")
    (for ([m (in-list '(br-parser-tools/lex br-parser-tools/lex-sre brag/support))])
      (check-false (module-declared? m #f) (format "~a" m)))))
