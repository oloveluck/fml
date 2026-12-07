#lang racket/base

;;; token.rkt — a token of the mapping language, as the tokenizer (lexer.rkt) makes it and the
;;; parser (descent.rkt) reads it.
;;;
;;; A Token is (tok type val offset line column span):
;;;   type   : a named kind — IDENTIFIER CALENDAR NUMBER STRING DELIM BDELIM BOOL DATE DATETIME
;;;            TIME EXTERNAL METADATA — or, for a keyword or a mark, its own text as a symbol
;;;            (`where`, `->`, `;`)
;;;   val    : IDENTIFIER and CALENDAR (a calendar word: `year` … `milliseconds`) a symbol; NUMBER
;;;            its lexeme; STRING ('…'), DELIM ("…") and BDELIM (`…`) the text between the quotes,
;;;            escapes read; BOOL #t|#f; DATE DATETIME TIME a date-lit, datetime-lit, time-lit of
;;;            the text after `@` (`@T`); EXTERNAL the constant's name; METADATA the line after its
;;;            `///`; a keyword or mark its text
;;;   offset : where it starts, as a port that counts lines says it: from 1, a character each,
;;;            `\r\n` one
;;;   line   : from 1; a line ends at `\n`, `\r` or `\r\n`
;;;   column : from 0; a tab moves to the next multiple of 8
;;;   span   : its length in positions
;;; The fields are those of the token the published rules' lexer makes (a brag token-struct:
;;; lexer-rules.rkt), which tests/lexer-test.rkt compares them with; the struct is this package's
;;; own, so that reading a map loads no lexer or parser generator.

(provide (struct-out tok))

(struct tok (type val offset line column span) #:transparent)
