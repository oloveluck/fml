#lang racket/base

;;; lexer-rules.rkt — the TOKEN RULES of the mapping language, as a lexer generated from them
;;; (br-parser-tools). They are published here; they are not what runs. The tokenizer that runs is
;;; lexer.rkt, written by hand, and tests/lexer-test.rkt holds the two to one answer (the same
;;; tokens or the same lex error). No program loads this module: the tests alone do.
;;;
;;; The rules follow the lexical rules of HL7's mapping.g4 ("Lexical rules from FhirPath":
;;; tests/antlr-test.rkt asks ANTLR's own lexer of it, and the two cut every text of the test alike
;;; where the text holds only tokens that file has): letters and digits are ASCII's, white space
;;; is space, tab and the two line ends, a `//` comment runs to the end of its line and a `/* */`
;;; one to the first `*/`, a 'text' ends at the first quote no backslash escapes — or, when there
;;; is none, at its last `\'`.
;;; They add what the specification's TEXT has and the g4 has not: `///` metadata lines (METADATA),
;;; "double-quoted" texts (DELIM). And they cut three things otherwise than the g4:
;;;   a `%constant` is one token, EXTERNAL (the g4: `%` and the name, with any space or comment
;;;     between, which are read as part of the token here);
;;;   `type+` is the keyword `type` and a `+` (the g4: one token; here `(type+1)` is an addition);
;;;   a backslash before a backtick escapes it in a `delimited identifier`, as in FHIRPath's own
;;;     grammar (mapping.g4's copy of the escapes lists `\"` where FHIRPath lists `` \` ``).
;;; The keywords of the two differ, and it changes no cut: `conceptmap`, `prefix`, `unmapped`,
;;; `for` and `type` are keywords here alone; FHIRPath's calendar words (`year` … `milliseconds`)
;;; are one kind of token here, CALENDAR, and sixteen keywords there.

(require brag/support
         br-parser-tools/lex
         (only-in fhir/diagnostic raise-diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic
                  diagnostic diagnostic-lang diagnostic-phase diagnostic-severity diagnostic-message diagnostic-loc
                  loc loc-source loc-line loc-column loc-position loc-span)
         (prefix-in : br-parser-tools/lex-sre)
         racket/contract
         "token.rkt"
         (only-in "lexer.rkt" unescape)
         (only-in fhirpath/parser/ast date-lit datetime-lit time-lit))

(provide (contract-out
          ;; rule-tokens : string -> (listof Token)   the tokens the rules make of a text, spaces
          ;; and comments left out; raises exn:fail:diagnostic at text that is no token
          [rule-tokens (-> string? list?)]))

(define (trim-ends s) (substring s 1 (sub1 (string-length s))))

(define-lex-abbrevs
  ;; letters and digits are ASCII's, as mapping.g4 writes them ([A-Za-z], [0-9])
  [letter (:or (:/ "a" "z") (:/ "A" "Z"))]
  [digit (:/ "0" "9")]
  [space (:or " " "\t" "\r" "\n")]
  [line-comment (:: "//" (:* (:~ "\r" "\n")))]
  ;; a comment ends at the first `*/`
  [block-comment (:: "/*" (complement (:: any-string "*/" any-string)) "*/")]
  [tz (:or "Z" (:: (:or "+" "-") digit digit ":" digit digit))]
  [timeformat (:: digit digit
                  (:? (:: ":" digit digit
                          (:? (:: ":" digit digit (:? (:: "." (:+ digit))))))))]
  [dateformat (:: digit digit digit digit
                  (:? (:: "-" digit digit (:? (:: "-" digit digit)))))]
  ;; what a quoted text holds: an escape (a backslash and the character after it) or any other
  ;; character but the quote
  [in-single (:or (:: "\\" any-char) (:~ "'" "\\"))]
  [in-double (:or (:: "\\" any-char) (:~ "\"" "\\"))]
  [in-backticks (:or (:: "\\" any-char) (:~ "`" "\\"))]
  ;; between the `%` of an external constant and its name: spaces and comments (HL7's grammar
  ;; makes them two tokens, `%` and the name); a `//` comment there runs to the end of its line
  [percent-gap (:* (:or space block-comment (:: line-comment (:or "\r" "\n"))))])

(define fml-lexer
  (lexer-srcloc
   [(eof) (void)]
   [space (token 'WS lexeme #:skip? #t)]
   ;; /// metadata line (before //): the raw remainder is parsed by the lowering. A markdown value
   ;; starts and ends with """ and may cover several lines.
   [(:: "///" (:* (:~ "\r" "\n" "\"")) "\"\"\"" (complement (:: any-string "\"\"\"" any-string)) "\"\"\"")
    (token 'METADATA (substring lexeme 3))]
   [(:: "///" (:* (:~ "\r" "\n"))) (token 'METADATA (substring lexeme 3))]
   [line-comment (token 'COMMENT lexeme #:skip? #t)]
   [block-comment (token 'COMMENT lexeme #:skip? #t)]

   ;; FHIRPath string literal (single-quoted)
   [(:: "'" (:* in-single) "'") (token 'STRING (unescape (trim-ends lexeme)))]
   ;; … and, as HL7's lexer reads it, one whose last character is a backslash, where no quote
   ;; closes the text read with that backslash as an escape (`'C:\'` at the end of a map; the
   ;; longest match takes the rule above whenever a later quote closes the text)
   [(:: "'" (:* in-single) "\\" "'") (token 'STRING (unescape (trim-ends lexeme)))]
   ;; FML delimited identifier / url / rule name (double-quoted)
   [(:: "\"" (:* in-double) "\"") (token 'DELIM (unescape (trim-ends lexeme)))]

   ;; a delimited identifier (backticks): an element name that is no simple name (`not-found`,
   ;; `group`), and the formal grammar's url
   [(:: "`" (:* in-backticks) "`") (token 'BDELIM (unescape (trim-ends lexeme)))]

   ;; temporal literals (FHIRPath)
   [(:: "@" "T" timeformat) (token 'TIME (time-lit (substring lexeme 2)))]
   [(:: "@" dateformat "T" (:? (:: timeformat (:? tz)))) (token 'DATETIME (datetime-lit (substring lexeme 1)))]
   [(:: "@" dateformat) (token 'DATE (date-lit (substring lexeme 1)))]

   [(:: (:+ digit) (:? (:: "." (:+ digit)))) (token 'NUMBER lexeme)]
   [(:or "true" "false") (token 'BOOL (string=? lexeme "true"))]

   ;; keywords: the FML surface + FHIRPath's operator keywords (emitted as literal-string tokens)
   [(:or "map" "uses" "alias" "imports" "let" "group" "extends" "where" "check" "log" "then"
         "conceptmap" "prefix" "unmapped" "for"
         "share" "single" "types" "type" "source" "queried" "target" "produced" "default"
         "first" "not_first" "last" "not_last" "only_one"
         "implies" "and" "or" "xor" "in" "contains" "is" "as" "div" "mod")
    (token lexeme lexeme)]
   [(:or "$this" "$index" "$total") (token lexeme lexeme)]
   ;; FHIRPath's calendar words: the units a number takes bare (`5 days`), and names everywhere else
   [(:or "year" "month" "week" "day" "hour" "minute" "second" "millisecond"
         "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds")
    (token 'CALENDAR (string->symbol lexeme))]

   ;; external constants (FHIRPath %name, %'a name', %`a name`)
   [(:: "%" percent-gap (:or letter "_") (:* (:or letter digit "_"))) (token 'EXTERNAL (after-percent lexeme))]
   [(:: "%" percent-gap "'" (:* in-single) "'") (token 'EXTERNAL (unescape (trim-ends (after-percent lexeme))))]
   [(:: "%" percent-gap "`" (:* in-backticks) "`") (token 'EXTERNAL (unescape (trim-ends (after-percent lexeme))))]

   ;; identifiers (the group flag `type+` is the keyword `type` and a `+`: a name never takes the
   ;; `+` after it, so `(a+1)` is an addition)
   [(:: (:or letter "_") (:* (:or letter digit "_")))
    (token 'IDENTIFIER (string->symbol lexeme))]

   ;; multi-char before single-char
   [(:or "->" "<<" ">>" ".." "<=" ">=" "!=" "!~") (token lexeme lexeme)]
   [(:or "." "[" "]" "(" ")" "," ";" ":" "{" "}" "|" "&" "+" "-" "*" "/" "=" "<" ">" "~")
    (token lexeme lexeme)]))

;; after-percent : string -> string   an external constant's text without its `%` and the spaces
;; and comments after it
(define (after-percent lexeme)
  (regexp-replace #px"^%(?:[ \t\r\n]|//[^\r\n]*|/[*](?s:.*?)[*]/)*" lexeme ""))

;; positioned : lexer-srcloc result -> token   the token with its line/column/position/span, so a
;; refusal is said there and a rule knows where it stood; unmatched text is a positioned LEX
;; diagnostic (fhir/diagnostic)
(define (positioned t)
  (cond [(srcloc-token? t)
         (define tok (srcloc-token-token t))
         (define sl (srcloc-token-srcloc t))
         (if (token-struct? tok)
             (token (token-struct-type tok) (token-struct-val tok)
                    #:line (srcloc-line sl) #:column (srcloc-column sl)
                    #:position (srcloc-position sl) #:span (srcloc-span sl)
                    #:skip? (token-struct-skip? tok))
             tok)]
        [else t]))
(define ((positioned-lexer lang lex) ip)
  (define-values (line col pos) (port-next-location ip))
  ;; the text that is no token, should there be one: from here to the next space, thirty characters at most
  (define ahead (let ([s (peek-string 30 0 ip)]) (if (eof-object? s) "" s)))
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (exn:fail:diagnostic? e))))
                   (lambda (e)
                     (raise-diagnostic (diagnostic lang 'lex 'error
                                                   (format "unrecognized text `~a`" (car (regexp-split #rx"[ \t\r\n]" ahead)))
                                                   (loc #f line (and col (add1 col)) pos #f))))])
    (positioned (lex ip))))

(define (tokenize ip)
  (port-count-lines! ip)
  (define next (positioned-lexer 'fml fml-lexer))
  (lambda () (next ip)))

;; rule-tokens : string -> (listof Token)
;; A `///` line is METADATA at the map's head (before every other token, or straight after the
;; four tokens of the `map` declaration) and a comment to the end of its line anywhere after: the
;; rules above know no head, so a METADATA token met after it is left out here, and the text
;; after its first line is given to the rules again.
(define (rule-tokens text)
  ;; from : index line-before position-before others declared? -> (listof Token)   the tokens of the
  ;; text from the index (a line's end, or the start), their places moved by what stood before
  (let from ([start 0] [lines 0] [positions 0] [others 0] [declared? #f])
    (define next (tokenize (open-input-string (substring text start))))
    ;; text that is no token: said at its place in the whole text
    (define (next/placed)
      (with-handlers ([exn:fail:diagnostic?
                       (lambda (e)
                         (define d (exn:fail:diagnostic-diagnostic e))
                         (define l (diagnostic-loc d))
                         (raise-diagnostic (diagnostic (diagnostic-lang d) (diagnostic-phase d) (diagnostic-severity d) (diagnostic-message d)
                                                       (loc (loc-source l) (+ lines (loc-line l)) (loc-column l) (+ positions (loc-position l)) (loc-span l)))))])
        (next)))
    (let loop ([others others] [declared? declared?] [acc '()])
      (define t (next/placed))
      (cond
        [(void? t) (reverse acc)]
        [(token-struct-skip? t) (loop others declared? acc)]
        [else
         (define here (tok (token-struct-type t) (token-struct-val t) (+ positions (token-struct-offset t))
                           (+ lines (token-struct-line t)) (token-struct-column t) (token-struct-span t)))
         (cond
           [(not (eq? (tok-type here) 'METADATA))
            (loop (add1 others) (or declared? (and (zero? others) (eq? (tok-type here) 'map))) (cons here acc))]
           [(or (zero? others) (and declared? (= others 4))) (loop others declared? (cons here acc))]
           [else
            ;; a comment: on from the end of its line (the index in the text of a place in it: one
            ;; character a position, a `\r\n` two)
            (define line-end
              (let find ([k start] [p (add1 positions)])
                (cond [(< p (tok-offset here))
                       (find (if (and (char=? (string-ref text k) #\return) (< (add1 k) (string-length text)) (char=? (string-ref text (add1 k)) #\newline)) (+ k 2) (add1 k))
                             (add1 p))]
                      [else (let end ([j k]) (if (or (= j (string-length text)) (memv (string-ref text j) '(#\return #\newline))) j (end (add1 j))))])))
            (define-values (line-count position-count)                    ; the lines and positions before `line-end`
              (let count ([k 0] [lines 0] [positions 0])
                (cond [(= k line-end) (values lines positions)]
                      [(and (char=? (string-ref text k) #\return) (< (add1 k) (string-length text)) (char=? (string-ref text (add1 k)) #\newline))
                       (count (+ k 2) (add1 lines) (add1 positions))]
                      [(memv (string-ref text k) '(#\return #\newline)) (count (add1 k) (add1 lines) (add1 positions))]
                      [else (count (add1 k) lines (add1 positions))])))
            (append (reverse acc) (from line-end line-count position-count others declared?))])]))))
