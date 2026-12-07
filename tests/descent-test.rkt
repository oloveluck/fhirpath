#lang racket/base

;;; descent-test.rkt — the parser in use (parser/descent.rkt, written by hand) reads exactly the
;;; published grammar (parser/grammar.rkt, brag's port of HL7's fhirpath.g4).
;;;
;;; For every text both are given the same tokens and must give one answer: the same AST (brag's
;;; tree lowered by ast.rkt's `lower`), or a refusal at the same token (the end of the text counted
;;; as one). Texts:
;;;   - every expression of HL7's suites (R4 and R5), valid and invalid;
;;;   - every FHIRPath expression of the core packages and the guides in fhir-spec: each
;;;     SearchParameter's `expression` and each StructureDefinition constraint's;
;;;   - generated: expressions grown from the grammar's productions (every operator, literal and
;;;     postfix form, keywords as names, nesting), each of those with one token removed, doubled,
;;;     swapped or replaced, and token soups that are mostly not FHIRPath;
;;;   - a number and the words that are operators and names (`5 is in desc`): every arrangement of
;;;     up to four such tokens, bare and as a sort key, and longer ones at random;
;;;   - EVERY sequence of one or two tokens, one token of each kind, and every sequence of three
;;;     over one token of each kind the grammar tells apart (one operator of a level).
;;; And reading a text, right or wrong, loads no brag grammar.

(require rackunit racket/list racket/file racket/string racket/runtime-path json
         (only-in fhir/package read-package)
         (only-in fhir/spec-package spec-package-path)
         (only-in brag/support token-struct-val)
         (only-in "../parser/descent.rkt" descend-program refused? refused-at)
         (submod "../parser/parse.rkt" grammar))

;; ---- one text, both ways ------------------------------------------------------------------------
;; one token of each kind the lexer makes, for asking brag whether a text ran out
(define kinds
  '("x" "5" "7L" "'s'" "true" "@2014" "@2014-01-25T14:30:00Z" "@T12:00" "%x" "." "(" ")" "[" "]" "{" "}" "," ";" ":"
    "+" "-" "*" "/" "&" "|" "=" "!=" "~" "!~" "<=" ">=" "<" ">" "and" "or" "xor" "implies" "in" "contains" "is" "as"
    "div" "mod" "asc" "desc" "sort" "$this" "$index" "$total"))
(define kind-tokens (map (lambda (k) (car (real-tokens-of k))) kinds))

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

;; ---- the HL7 suites -----------------------------------------------------------------------------
(define (unescape-xml s)
  (for/fold ([s s]) ([e (in-list '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("&apos;" . "'") ("&amp;" . "&")))])
    (string-replace s (car e) (cdr e))))
(define suite-texts
  (for*/list ([f (in-list '("tests-fhir-r4.xml" "tests-fhir-r5.xml"))]
              [m (in-list (regexp-match* #px"<expression[^>]*>([^<]*)</expression>"
                                         (file->string (collection-file-path (string-append "tests/vendor/" f) "fhirpath"))
                                         #:match-select cadr))])
    (unescape-xml m)))
(define suites (compare suite-texts))
(report "HL7 suites" suites)
(check-true (> (tally-read suites) 1000))

;; ---- the packages ---------------------------------------------------------------------------------
;; package-expressions : path -> (listof String)   SearchParameter and constraint expressions
(define (package-expressions tgz)
  (define-values (_m resources examples)
    (read-package tgz #:select (lambda (name) (regexp-match? #rx"(SearchParameter|StructureDefinition)-" name))))
  (define (walk v)
    (cond [(hash? v) (append (let ([e (hash-ref v 'expression #f)]) (if (and (string? e) (or (hash-has-key? v 'key) (hash-has-key? v 'base))) (list e) '()))
                             (append-map walk (hash-values v)))]
          [(list? v) (append-map walk v)]
          [else '()]))
  (append-map (lambda (r) (walk (if (pair? r) (cdr r) r))) (append resources examples)))
(define package-names
  '("hl7.fhir.r4.core.tgz" "hl7.fhir.r5.core.tgz" "hl7.fhir.us.core.tgz" "hl7.fhir.uv.ips.tgz"
    "hl7.fhir.us.mcode-4.0.0.tgz" "hl7.fhir.uv.crmi-2.0.0.tgz"))
(define package-texts
  (append* (for*/list ([n (in-list package-names)] [p (in-value (spec-package-path n #:optional? #t))] #:when p)
             (package-expressions p))))
(cond
  [(null? package-texts) (printf "  packages: fhir-spec not installed, skipped\n")]
  [else
   (define packages (compare package-texts))
   (report "packages" packages)
   (check-true (> (tally-texts packages) 2000))
   (check-equal? (tally-read packages) (tally-texts packages) "every published expression is read")])

;; ---- generated -------------------------------------------------------------------------------------
;; grown from the grammar: a pseudo-random generator with a fixed seed, so a failure repeats
(define rng (make-pseudo-random-generator))
(parameterize ([current-pseudo-random-generator rng]) (random-seed 20261114))
(define (pick xs) (list-ref xs (random (length xs) rng)))
(define (chance n) (< (random 100 rng) n))
(define names '("name" "given" "Patient" "value" "code" "as" "is" "in" "contains" "`div`" "_x1" "System"
                "asc" "desc" "sort"))
(define (gen-literal)
  (pick (list "1" "0.50" "42L" "'text'" "'a\\'b'" "true" "false" "@2014-01-25" "@2014-01-25T14:30:00Z" "@T12:00"
              "{}" "4 'mg'" "5 days" "1 year" "2.5 'cm'" "%context" "%`us-zip`" "$this" "$index" "$total")))
(define binary-ops '("implies" "or" "xor" "and" "in" "contains" "=" "!=" "~" "!~" "<=" ">=" "<" ">" "|" "+" "-" "&" "*" "/" "div" "mod"))
(define (gen-expr depth)
  (cond
    [(or (<= depth 0) (chance 25)) (if (chance 50) (gen-literal) (pick names))]
    [else
     (case (random 11 rng)
       [(0 1) (format "~a ~a ~a" (gen-expr (sub1 depth)) (pick binary-ops) (gen-expr (sub1 depth)))]
       [(2) (format "~a.~a" (gen-expr (sub1 depth)) (pick (append names '("$this" "$index"))))]
       [(3) (format "~a.~a(~a)" (gen-expr (sub1 depth)) (pick '("where" "exists" "as" "is" "ofType" "iif" "contains"))
                    (string-join (for/list ([_ (in-range (random 3 rng))]) (gen-expr (sub1 depth))) ", "))]
       [(4) (format "~a[~a]" (gen-expr (sub1 depth)) (gen-expr (sub1 depth)))]
       [(5) (format "(~a)" (gen-expr (sub1 depth)))]
       [(6) (format "~a~a" (pick '("-" "+")) (gen-expr (sub1 depth)))]
       [(7) (format "~a ~a ~a" (gen-expr (sub1 depth)) (pick '("is" "as")) (pick '("Quantity" "System.Integer" "FHIR.string" "is")))]
       ;; 3.0.0: sort() keys with a direction, and instance selectors
       [(8) (format "~a.sort(~a)" (gen-expr (sub1 depth))
                    (string-join (for/list ([_ (in-range (random 3 rng))])
                                   (format "~a~a" (gen-expr (sub1 depth)) (pick '("" " asc" " desc"))))
                                 ", "))]
       [(9) (format "~a { ~a }" (pick '("Coding" "FHIR.Coding" "Period" "System.Quantity" "as"))
                    (if (chance 20) ":"
                        (string-join (for/list ([_ (in-range (add1 (random 3 rng)))])
                                       (format "~a: ~a" (pick names) (gen-expr (sub1 depth))))
                                     ", ")))]
       [else (format "~a(~a)" (pick '("today" "now" "iif" "where")) (gen-expr (sub1 depth)))])]))
;; a token soup: the pieces of FHIRPath, in no particular order
(define pieces (append binary-ops names '("." "(" ")" "[" "]" "," ";" "{" "}" ":" "1" "7L" "'s'" "@2014" "%x" "$this" "5" "days" "'mg'" "is" "as")))
(define (gen-soup) (string-join (for/list ([_ (in-range (add1 (random 7 rng)))]) (pick pieces)) " "))

(define generated-texts (for/list ([_ (in-range 3000)]) (gen-expr 4)))
(define generated (compare generated-texts))
(report "generated expressions" generated)
(check-true (> (tally-read generated) 1000) "the generator writes mostly FHIRPath")

;; each generated expression with one token removed, doubled, swapped with the next or replaced
(define (mutant text)
  (define tokens (string-split text))
  (cond
    [(null? tokens) text]
    [else
     (define i (random (length tokens) rng))
     (define-values (before from) (split-at tokens i))
     (string-join
      (case (random 4 rng)
        [(0) (append before (cdr from))]
        [(1) (append before (list (car from)) from)]
        [(2) (if (pair? (cdr from)) (append before (list (cadr from) (car from)) (cddr from)) (append before (cdr from)))]
        [else (append before (list (pick kinds)) (cdr from))])
      " ")]))
(define mutants (compare (map mutant generated-texts)))
(report "generated expressions, one token changed" mutants)
(check-true (> (- (tally-texts mutants) (tally-read mutants)) 500) "most changed expressions are refused")

(define soups (compare (for/list ([_ (in-range 3000)]) (gen-soup))))
(report "token soups" soups)

;; ---- a number, and the words that are operators and names ------------------------------------------
;; (the brag grammar once let any name be a number's unit, and these texts read two ways)
(define word-pieces '("5" "is" "in" "desc" "+" "x" "."))
(define (arrangements pieces n)
  (if (zero? n) '(()) (for*/list ([rest (in-list (arrangements pieces (sub1 n)))] [p (in-list pieces)]) (cons p rest))))
(define word-texts
  (append*
   (for*/list ([n (in-range 1 5)] [a (in-list (arrangements word-pieces n))])
     (define text (string-join a " "))
     (list text (string-append "x.sort(" text ")")))))
(define more-word-pieces '("5" "is" "as" "in" "contains" "asc" "desc" "+" "-" "x" "." "," "(" ")" "5" "is" "in"))
(define long-word-texts
  (for/list ([_ (in-range 1500)])
    (define text (string-join (for/list ([_ (in-range (+ 4 (random 9 rng)))]) (pick more-word-pieces)) " "))
    (if (chance 50) (string-append "x.sort(" text ")") text)))
(define words (compare (append word-texts long-word-texts)))
(report "a number and the words that are operators and names" words)
(check-true (> (tally-read words) 400) "many of them are FHIRPath")

;; ---- every short sequence ----------------------------------------------------------------------------
(define (sequences pieces n) (map (lambda (a) (string-join a " ")) (arrangements pieces n)))
(define short (compare (append (sequences kinds 1) (sequences kinds 2))))
(report (format "every sequence of one or two tokens of ~a kinds" (length kinds)) short)
(check-equal? (tally-texts short) (+ (length kinds) (expt (length kinds) 2)))
;; one token of each kind the grammar tells apart
(define told-apart
  '("x" "5" "7L" "'s'" "true" "@2014" "%x" "." "(" ")" "[" "]" "{" "}" "," ";" ":"
    "+" "*" "|" "=" "<" "and" "in" "is" "desc" "sort" "$this"))
(define threes (compare (sequences told-apart 3)))
(report (format "every sequence of three tokens of ~a kinds" (length told-apart)) threes)
(check-equal? (tally-texts threes) (expt (length told-apart) 3))

;; ---- nothing loads the published grammar to read a text ----------------------------------------------
(define-runtime-path parse-module "../parser/parse.rkt")
(define-runtime-path grammar-module "../parser/grammar.rkt")
(parameterize ([current-namespace (make-base-empty-namespace)])
  (define parse (dynamic-require parse-module 'parse-fhirpath-program))
  (for ([text (in-list '("Patient.name.given" "5 is" "a.where(" "a ) b" "x.sort(5 desc)"))])
    (with-handlers ([exn:fail? void]) (parse text)))
  (check-false (module-declared? grammar-module #f) "reading a text, right or wrong, loads no brag grammar"))
