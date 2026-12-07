#lang racket/base

;;; token.rkt — a token of FHIRPath, as the tokenizer (lexer.rkt) makes it and the parser
;;; (descent.rkt) reads it.
;;;
;;; A Token is (tok type val offset line column span):
;;;   type   : NUMBER LONG STRING BOOL IDENTIFIER DATE DATETIME TIME, or the token's own text as a
;;;            symbol for a word or mark the grammar writes as a literal (`and`, `days`, `<=`, `%`)
;;;   val    : NUMBER its lexeme; LONG a long-lit of its digits; STRING the text, escapes read;
;;;            BOOL #t|#f; IDENTIFIER a symbol (a delimited one's escapes read); DATE DATETIME TIME
;;;            a date-lit, datetime-lit, time-lit of the text after `@` (`@T`); a literal its text
;;;   offset : where it starts, as a port that counts lines says it: from 1, a character each,
;;;            `\r\n` one
;;;   line   : from 1; a line ends at `\n`, `\r` or `\r\n`
;;;   column : from 0; a tab moves to the next multiple of 8
;;;   span   : its length in positions
;;; The fields are those of the token the published rules' lexer makes (a brag token-struct:
;;; lexer-rules.rkt), which tests/lexer-test.rkt compares them with; the struct is this package's
;;; own so that reading an expression loads no parser generator.

(provide (struct-out tok))

(struct tok (type val offset line column span) #:transparent)
