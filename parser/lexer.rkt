#lang racket/base

;;; lexer.rkt — THE TOKENIZER of the mapping language: text -> the tokens the parser reads,
;;; written by hand.
;;;
;;; It scans the string a character at a time and cuts each token out once. What a token is, is
;;; published as rules (lexer-rules.rkt: a lexer generated from them, which follows the lexical
;;; rules of HL7's mapping.g4 and adds the forms of the specification's text); that module is not
;;; what runs, this one is, and tests/lexer-test.rkt holds the two to one answer for every text
;;; of the corpora and every short string: the same tokens — type, value, line, column, position,
;;; span — or the same lex error, word for word, at the same place.
;;;
;;; A Token is a `tok` (token.rkt). The places are counted as a port that counts lines counts
;;; them (`\r\n` one position and one line end, a tab to the next multiple of 8), so that they
;;; are the places the rules' lexer gives. White space and comments are no tokens here (the rules
;;; make skipped tokens of them).
;;;
;;; A `///` line is the map's METADATA at the map's head — before every other token, or straight
;;; after the four tokens of the `map` declaration — where it may be markdown over several lines
;;; (`/// title = """ … """`). Anywhere after the head it is a comment to the end of its line, as
;;; every `//` line is to HL7's lexer (`/// a note` inside a group); `tokenize/comments` answers
;;; those lines too, for the note parse.rkt makes of one that reads as metadata.
;;;
;;; Text that is no token is a lex diagnostic at the character where it starts, quoting from there
;;; to the next space: "unrecognized text `^abc`".

(require racket/contract
         "token.rkt"
         (only-in fhir/diagnostic diagnostic loc raise-diagnostic)
         (only-in fhirpath/parser/ast date-lit datetime-lit time-lit))

(provide (contract-out
          ;; tokenize : string -> (listof Token)   raises exn:fail:diagnostic at text that is no token
          [tokenize (-> string? list?)]
          ;; tokenize/comments : string -> (values (listof Token) (listof Token))   the tokens, and
          ;; the `///` lines after the map's head (comments), each as a METADATA token
          [tokenize/comments (-> string? (values list? list?))]
          ;; unescape : string -> string   a quoted text's escapes read
          [unescape (-> string? string?)]))

;; ---- the words that are tokens of their own ---------------------------------------------------------
;; the mapping language's keywords and FHIRPath's operator words: each a token whose type is the
;; word (the parser takes most of them as names too)
(define keywords
  '("map" "uses" "alias" "imports" "let" "group" "extends" "where" "check" "log" "then"
    "conceptmap" "prefix" "unmapped" "for"
    "share" "single" "types" "type" "source" "queried" "target" "produced" "default"
    "first" "not_first" "last" "not_last" "only_one"
    "implies" "and" "or" "xor" "in" "contains" "is" "as" "div" "mod"))
;; FHIRPath's calendar words: the units a number takes bare (`5 days`), names everywhere else
(define calendar-words
  '("year" "month" "week" "day" "hour" "minute" "second" "millisecond"
    "years" "months" "weeks" "days" "hours" "minutes" "seconds" "milliseconds"))
;; words : word -> (cons type val) | #f   a word that is not a plain name
(define words
  (let* ([h (hash "true" (cons 'BOOL #t) "false" (cons 'BOOL #f))]
         [h (for/fold ([h h]) ([w (in-list keywords)]) (hash-set h w (cons (string->symbol w) w)))]
         [h (for/fold ([h h]) ([w (in-list calendar-words)]) (hash-set h w (cons 'CALENDAR (string->symbol w))))])
    h))

;; marks : by character code -> (cons type val) | #f   the marks of one character
(define (mark s) (cons (string->symbol s) s))
(define marks
  (let ([v (make-vector 128 #f)])
    (for ([m (in-list '("." "[" "]" "(" ")" "," ";" ":" "{" "}" "|" "&" "+" "-" "*" "/" "=" "<" ">" "~"))])
      (vector-set! v (char->integer (string-ref m 0)) (mark m)))
    v))
;; the marks of two characters, by their first
(define arrow (mark "->")) (define open-mode (mark "<<")) (define close-mode (mark ">>"))
(define to (mark "..")) (define less-equal (mark "<=")) (define greater-equal (mark ">="))
(define not-equal (mark "!=")) (define not-equivalent (mark "!~"))
(define special-variables (map mark '("$this" "$index" "$total")))

;; ---- characters -------------------------------------------------------------------------------------
;; letters and digits are ASCII's, as mapping.g4 writes them
(define (digit? c) (char<=? #\0 c #\9))
(define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\_)))
(define (word-char? c) (or (letter? c) (digit? c)))
(define (space? c) (or (char=? c #\space) (char=? c #\tab) (char=? c #\return) (char=? c #\newline)))
(define (line-end? c) (or (char=? c #\return) (char=? c #\newline)))

;; unescape : string -> string   the escapes of a quoted text read: `\uXXXX` the character of
;; that code (two of them that are a surrogate pair one character; half a pair alone U+FFFD),
;; `\n` `\t` `\r` `\f` the control characters, any other `\c` the character c (a `\u` that four
;; hex digits do not follow is a `u`)
(define (unescape s)
  (regexp-replace* #px"\\\\(u[dD][89abAB][0-9a-fA-F]{2}\\\\u[dD][c-fC-F][0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|.)" s
    (lambda (_ g)
      (define (code from) (string->number (substring g from (+ from 4)) 16))
      (cond
        [(= (string-length g) 11)                                ; a surrogate pair
         (string (integer->char (+ #x10000 (* (- (code 1) #xD800) #x400) (- (code 7) #xDC00))))]
        [(= (string-length g) 5)
         (define c (code 1))
         (string (if (<= #xD800 c #xDFFF) #\uFFFD (integer->char c)))]
        [else (case g
                [("n") "\n"] [("t") "\t"] [("r") "\r"] [("f") "\f"]
                [else g])]))))

;; ---- scanning ---------------------------------------------------------------------------------------
;; Each scanner takes the text and where a token might start and answers the index after the
;; token, or #f when none starts there.

;; quoted-end : string index char -> (values end|#f escapes?)   the index after the text quoted from
;; `from` (the opening quote) to the next quote that no backslash stands before; a backslash and
;; the character after it are one
(define (quoted-end s from quote)
  (define n (string-length s))
  (let loop ([j (add1 from)] [escapes? #f])
    (cond
      [(>= j n) (values #f escapes?)]
      [else
       (define c (string-ref s j))
       (cond [(char=? c quote) (values (add1 j) escapes?)]
             [(char=? c #\\) (if (< (add1 j) n) (loop (+ j 2) #t) (values #f #t))]
             [else (loop (add1 j) escapes?)])])))

;; last-escaped-quote : string index -> end | #f   for a 'text that no quote closes: the index
;; after the last `\'` of it. HL7's lexer reads such a text up to there, the backslash a plain
;; character (`'C:\'` at the end of a map); a text a later quote closes it reads as `quoted-end`.
(define (last-escaped-quote s from)
  (define n (string-length s))
  (let loop ([j (add1 from)] [last #f])
    (cond
      [(>= j n) last]
      [(char=? (string-ref s j) #\\)
       (if (< (add1 j) n)
           (loop (+ j 2) (if (char=? (string-ref s (add1 j)) #\') (+ j 2) last))
           last)]
      [else (loop (add1 j) last)])))

;; digits : string index count -> boolean   `count` digits stand from the index
(define (digits? s j count)
  (and (<= (+ j count) (string-length s))
       (let loop ([k 0]) (or (= k count) (and (digit? (string-ref s (+ j k))) (loop (add1 k)))))))
(define (char-at? s j c) (and (< j (string-length s)) (char=? (string-ref s j) c)))

;; time-end : string index -> end | #f   dd(:dd(:dd(.d+)?)?)? from the index
(define (time-end s j)
  (and (digits? s j 2)
       (let ([j (+ j 2)])
         (if (and (char-at? s j #\:) (digits? s (add1 j) 2))
             (let ([j (+ j 3)])
               (if (and (char-at? s j #\:) (digits? s (add1 j) 2))
                   (let ([j (+ j 3)])
                     (if (and (char-at? s j #\.) (digits? s (add1 j) 1))
                         (let loop ([k (+ j 2)]) (if (and (< k (string-length s)) (digit? (string-ref s k))) (loop (add1 k)) k))
                         j))
                   j))
             j))))
;; date-end : string index -> end | #f   dddd(-dd(-dd)?)? from the index
(define (date-end s j)
  (and (digits? s j 4)
       (let ([j (+ j 4)])
         (if (and (char-at? s j #\-) (digits? s (add1 j) 2))
             (let ([j (+ j 3)])
               (if (and (char-at? s j #\-) (digits? s (add1 j) 2)) (+ j 3) j))
             j))))
;; zone-end : string index -> end   after Z or ±dd:dd at the index, else the index
(define (zone-end s j)
  (cond [(char-at? s j #\Z) (add1 j)]
        [(and (or (char-at? s j #\+) (char-at? s j #\-)) (digits? s (add1 j) 2) (char-at? s (+ j 3) #\:) (digits? s (+ j 4) 2)) (+ j 6)]
        [else j]))

;; metadata-end : string index -> end   a `///` line from the index: to the end of the line, or —
;; when the first quote of the line begins `"""` and another `"""` closes it — to the end of that
;; markdown, when that is further (as the rules' longest match takes it: the text between the two
;; holds no `"""`, so of a run of quotes the last three that leave none before them close it)
(define (metadata-end s from)
  (define n (string-length s))
  (define line (let loop ([j from]) (if (or (= j n) (line-end? (string-ref s j))) j (loop (add1 j)))))
  (define quote (let loop ([j from]) (cond [(= j line) #f] [(char=? (string-ref s j) #\") j] [else (loop (add1 j))])))
  (define (triple? j) (and (<= (+ j 3) n) (char=? (string-ref s j) #\") (char=? (string-ref s (+ j 1)) #\") (char=? (string-ref s (+ j 2)) #\")))
  (cond
    [(and quote (triple? quote))
     (define close (let loop ([j (+ quote 3)]) (cond [(> (+ j 3) n) #f] [(triple? j) j] [else (loop (add1 j))])))
     (cond [close (max line (+ 3 (cond [(triple? (+ close 2)) (+ close 2)] [(triple? (+ close 1)) (+ close 1)] [else close])))]
           [else line])]
    [else line]))

;; comment-end : string index -> end | #f   after the `/* … */` that begins at the index
(define (comment-end s from)
  (define n (string-length s))
  (let loop ([j (+ from 2)])
    (cond [(>= (add1 j) n) #f]
          [(and (char=? (string-ref s j) #\*) (char=? (string-ref s (add1 j)) #\/)) (+ j 2)]
          [else (loop (add1 j))])))
;; line-end : string index -> index   the end of the line the index is in
(define (line-end s from)
  (define n (string-length s))
  (let loop ([j from]) (if (or (= j n) (line-end? (string-ref s j))) j (loop (add1 j)))))
(define (word-end s from)
  (define n (string-length s))
  (let loop ([j from]) (if (and (< j n) (word-char? (string-ref s j))) (loop (add1 j)) j)))

;; after-percent : string index -> index | #f   past the spaces and comments that may stand between
;; the `%` of an external constant and its name (HL7's grammar makes them two tokens); #f when a
;; comment there does not end
(define (after-percent s from)
  (define n (string-length s))
  (let loop ([j from])
    (cond
      [(>= j n) j]
      [(space? (string-ref s j)) (loop (add1 j))]
      [(and (char=? (string-ref s j) #\/) (char-at? s (add1 j) #\/))
       (let ([e (line-end s j)]) (if (= e n) #f (loop e)))]
      [(and (char=? (string-ref s j) #\/) (char-at? s (add1 j) #\*))
       (let ([e (comment-end s j)]) (and e (loop e)))]
      [else j])))

;; tokenize : string -> (listof Token)
(define (tokenize s)
  (define-values (tokens comments) (tokenize/comments s))
  tokens)

;; tokenize/comments : string -> (values (listof Token) (listof Token))
(define (tokenize/comments s)
  (define n (string-length s))
  ;; the map's head: how many tokens that are no metadata have been cut, and whether the first of
  ;; them was `map`; and the `///` lines met after the head
  (define others 0)
  (define declared? #f)
  (define late '())
  (define (at-head?) (or (zero? others) (and declared? (= others 4))))
  (define (counted! type)
    (unless (eq? type 'METADATA)
      (when (and (zero? others) (eq? type 'map)) (set! declared? #t))
      (set! others (add1 others))))
  ;; the place of the character at `i`: its line, column and position, moved on as tokens are cut
  (let loop ([i 0] [line 1] [col 0] [pos 1] [acc '()])
    ;; moved : index -> (values line column position)   the place after the characters [i, to)
    (define (moved to)
      (let walk ([k i] [line line] [col col] [pos pos])
        (cond
          [(= k to) (values line col pos)]
          [else
           (define c (string-ref s k))
           (cond
             [(char=? c #\newline)
              (if (and (> k 0) (char=? (string-ref s (sub1 k)) #\return))
                  (walk (add1 k) line col pos)
                  (walk (add1 k) (add1 line) 0 (add1 pos)))]
             [(char=? c #\return) (walk (add1 k) (add1 line) 0 (add1 pos))]
             [(char=? c #\tab) (walk (add1 k) line (+ (- col (remainder col 8)) 8) (add1 pos))]
             [else (walk (add1 k) line (add1 col) (add1 pos))])])))
    ;; skip : index -> the tokens   white space or a comment up to `to`
    (define (skip to)
      (define-values (line* col* pos*) (moved to))
      (loop to line* col* pos* acc))
    ;; cut : type val index -> the tokens   the token of the characters [i, to)
    (define (cut type val to)
      (define-values (line* col* pos*) (moved to))
      (counted! type)
      (loop to line* col* pos* (cons (tok type val pos line col (- pos* pos)) acc)))
    ;; plain : type val index -> the tokens   a token of one line with no tab in it: its
    ;; characters are its positions
    (define (plain type val to)
      (define span (- to i))
      (counted! type)
      (loop to line (+ col span) (+ pos span) (cons (tok type val pos line col span) acc)))
    (define (literal m to) (plain (car m) (cdr m) to))
    ;; no-token : -> does not return   the text from here is no token
    (define (no-token)
      (define ahead (substring s i (min n (+ i 30))))
      (raise-diagnostic (diagnostic 'fml 'lex 'error
                                    (format "unrecognized text `~a`"
                                            (substring ahead 0 (let find ([k 0]) (if (or (= k (string-length ahead)) (space? (string-ref ahead k))) k (find (add1 k))))))
                                    (loc #f line (add1 col) pos #f))))
    ;; quoted : type char -> the tokens   a text in quotes
    (define (quoted type quote)
      (define-values (end escapes?) (quoted-end s i quote))
      (cond [end (cut type (let ([inner (substring s (add1 i) (sub1 end))]) (if escapes? (unescape inner) inner)) end)]
            [(and (char=? quote #\') (last-escaped-quote s i))
             => (lambda (end) (cut type (unescape (substring s (add1 i) (sub1 end))) end))]
            [else (no-token)]))
    (cond
      [(= i n) (values (reverse acc) (reverse late))]
      [else
       (define c (string-ref s i))
       (define c2 (and (< (add1 i) n) (string-ref s (add1 i))))
       (cond
         [(char=? c #\space) (loop (add1 i) line (add1 col) (add1 pos) acc)]
         [(or (char=? c #\newline) (char=? c #\return) (char=? c #\tab)) (skip (add1 i))]
         [(letter? c)
          (define end (word-end s i))
          (define word (substring s i end))
          (define known (hash-ref words word #f))
          (if known (plain (car known) (cdr known) end) (plain 'IDENTIFIER (string->symbol word) end))]
         [(digit? c)
          (define whole (let find ([j (add1 i)]) (if (and (< j n) (digit? (string-ref s j))) (find (add1 j)) j)))
          (define end
            (if (and (char-at? s whole #\.) (digits? s (add1 whole) 1))
                (let find ([j (+ whole 2)]) (if (and (< j n) (digit? (string-ref s j))) (find (add1 j)) j))
                whole))
          (plain 'NUMBER (substring s i end) end)]
         [(char=? c #\/)
          (cond
            [(eqv? c2 #\/)
             (cond
               [(not (char-at? s (+ i 2) #\/)) (skip (line-end s i))]
               [(at-head?) (let ([end (metadata-end s i)]) (cut 'METADATA (substring s (+ i 3) end) end))]
               [else                                             ; after the head: a comment, to the end of its line
                (define end (line-end s i))
                (set! late (cons (tok 'METADATA (substring s (+ i 3) end) pos line col (- end i)) late))
                (skip end)])]
            [(and (eqv? c2 #\*) (comment-end s i)) => skip]
            [else (literal (vector-ref marks (char->integer c)) (add1 i))])]
         [(char=? c #\') (quoted 'STRING #\')]
         [(char=? c #\") (quoted 'DELIM #\")]
         [(char=? c #\`) (quoted 'BDELIM #\`)]
         [(char=? c #\-) (if (eqv? c2 #\>) (literal arrow (+ i 2)) (literal (vector-ref marks 45) (add1 i)))]
         [(char=? c #\<) (cond [(eqv? c2 #\<) (literal open-mode (+ i 2))]
                               [(eqv? c2 #\=) (literal less-equal (+ i 2))]
                               [else (literal (vector-ref marks 60) (add1 i))])]
         [(char=? c #\>) (cond [(eqv? c2 #\>) (literal close-mode (+ i 2))]
                               [(eqv? c2 #\=) (literal greater-equal (+ i 2))]
                               [else (literal (vector-ref marks 62) (add1 i))])]
         [(char=? c #\.) (if (eqv? c2 #\.) (literal to (+ i 2)) (literal (vector-ref marks 46) (add1 i)))]
         [(char=? c #\!) (cond [(eqv? c2 #\=) (literal not-equal (+ i 2))]
                               [(eqv? c2 #\~) (literal not-equivalent (+ i 2))]
                               [else (no-token)])]
         [(and (char<? c #\u80) (vector-ref marks (char->integer c))) => (lambda (m) (literal m (add1 i)))]
         [(char=? c #\@)
          (cond
            [(eqv? c2 #\T)
             (define end (time-end s (+ i 2)))
             (if end (plain 'TIME (time-lit (substring s (+ i 2) end)) end) (no-token))]
            [(date-end s (add1 i))
             => (lambda (date)
                  (cond [(char-at? s date #\T)
                         (define time (time-end s (add1 date)))
                         (define end (if time (zone-end s time) (add1 date)))
                         (plain 'DATETIME (datetime-lit (substring s (add1 i) end)) end)]
                        [else (plain 'DATE (date-lit (substring s (add1 i) date)) date)]))]
            [else (no-token)])]
         [(char=? c #\$)
          (define special
            (for/first ([v (in-list special-variables)]
                        #:when (let ([w (cdr v)]) (and (<= (+ i (string-length w)) n) (string=? (substring s i (+ i (string-length w))) w))))
              v))
          (if special (literal special (+ i (string-length (cdr special)))) (no-token))]
         [(char=? c #\%)
          (define at (after-percent s (add1 i)))
          (define first (and at (< at n) (string-ref s at)))
          (cond
            [(not first) (no-token)]
            [(letter? first) (let ([end (word-end s at)]) (cut 'EXTERNAL (substring s at end) end))]
            [(or (char=? first #\') (char=? first #\`))
             (define-values (end escapes?) (quoted-end s at first))
             (if end
                 (cut 'EXTERNAL (let ([inner (substring s (add1 at) (sub1 end))]) (if escapes? (unescape inner) inner)) end)
                 (no-token))]
            [else (no-token)])]
         [else (no-token)])])))

(module+ test
  (require rackunit (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic-message diagnostic-loc loc-line loc-column loc-position))
  (define (kinds text) (for/list ([t (in-list (tokenize text))]) (list (tok-type t) (tok-val t))))
  (define (places text) (for/list ([t (in-list (tokenize text))]) (list (tok-line t) (tok-column t) (tok-offset t) (tok-span t))))
  ;; words, marks, numbers, names
  (check-equal? (kinds "map uses days day_x true x1 _y 5 1.5 5.") '((map "map") (uses "uses") (CALENDAR days) (IDENTIFIER day_x) (BOOL #t) (IDENTIFIER x1) (IDENTIFIER _y) (NUMBER "5") (NUMBER "1.5") (NUMBER "5") (|.| ".")))
  (check-equal? (kinds "a->b <<type+>> 0..* x<=y !~ !=") '((IDENTIFIER a) (-> "->") (IDENTIFIER b) (<< "<<") (type "type") (+ "+") (>> ">>") (NUMBER "0") (.. "..") (* "*") (IDENTIFIER x) (<= "<=") (IDENTIFIER y) (!~ "!~") (!= "!=")))
  ;; quoted texts: their escapes read; a 'text that no quote closes ends at its last \'
  (check-equal? (kinds "'a\\'b' \"c\\n\" `d-e` 'f\\u0041'") '((STRING "a'b") (DELIM "c\n") (BDELIM "d-e") (STRING "fA")))
  (check-equal? (kinds "x 'C:\\'") '((IDENTIFIER x) (STRING "C:\\")))
  (check-equal? (map cadr (kinds "'\\u12' '\\ud83d\\ude00' '\\ud83d' '\\q\\\\'")) (list "u12" "\U1F600" "\uFFFD" "q\\"))
  (check-equal? (kinds "'a\\' + 'b") '((STRING "a' + ") (IDENTIFIER b)))              ; … and a later quote closes it, the escape an escape
  ;; dates and times
  (check-equal? (map car (kinds "@2020 @2020-01-02T @2020-01-02T10:00:00.5+01:00 @T10:30 @2020T10Z")) '(DATE DATETIME DATETIME TIME DATETIME))
  (check-equal? (kinds "@T10:5") (list (list 'TIME (time-lit "10")) '(: ":") '(NUMBER "5")))
  ;; comments: to the end of the line, to the first `*/`; a comment that does not end is a `/` and a `*`
  (check-equal? (kinds "a // b\nc /* d **/ e /* f") '((IDENTIFIER a) (IDENTIFIER c) (IDENTIFIER e) (/ "/") (* "*") (IDENTIFIER f)))
  ;; metadata lines, a markdown value over lines
  (check-equal? (kinds "/// url = 'x'\n/// title = \"\"\"\nA\nB\n\"\"\"\nmap") '((METADATA " url = 'x'") (METADATA " title = \"\"\"\nA\nB\n\"\"\"") (map "map")))
  ;; … at the map's head: before any other token and straight after the `map` declaration. After
  ;; that a `///` line is a comment to the end of its line
  (check-equal? (map car (kinds "/// a\nmap `u` = n\n/// b\nuses `s` as source\n/// c = \"\"\"\nx\n"))
                '(METADATA map BDELIM = IDENTIFIER METADATA uses BDELIM as source IDENTIFIER))
  (check-equal? (let-values ([(tokens comments) (tokenize/comments "group g /// title = 'x'\n(")]) (list (map tok-type tokens) (map tok-val comments)))
                '((group IDENTIFIER |(|) (" title = 'x'")))
  ;; external constants: the name, quoted or not, spaces and comments after the `%`
  (check-equal? (kinds "%a %'b c' %`d` % e % /* c */ f %// c\n g") '((EXTERNAL "a") (EXTERNAL "b c") (EXTERNAL "d") (EXTERNAL "e") (EXTERNAL "f") (EXTERNAL "g")))
  ;; places: a tab to the next multiple of 8, `\r\n` one position
  (check-equal? (places "a\tb\r\n  c") '((1 0 1 1) (1 8 3 1) (2 2 7 1)))
  (check-equal? (places "'a\r\nb' c") '((1 0 1 5) (2 3 7 1)))
  ;; text that is no token: where it starts, quoted to the next space
  (define (refused text)
    (with-handlers ([exn:fail:diagnostic? (lambda (e) (let ([d (exn:fail:diagnostic-diagnostic e)]) (list (diagnostic-message d) (loc-line (diagnostic-loc d)) (loc-column (diagnostic-loc d)) (loc-position (diagnostic-loc d)))))])
      (tokenize text)))
  (check-equal? (refused "map oops ^abc def") '("unrecognized text `^abc`" 1 10 10))
  (check-equal? (refused "a\n $foo") '("unrecognized text `$foo`" 2 2 4))
  (check-equal? (refused "x \"abc") '("unrecognized text `\"abc`" 1 3 3))
  (check-equal? (refused "é") '("unrecognized text `é`" 1 1 1))
  (check-equal? (refused "@20") '("unrecognized text `@20`" 1 1 1))
  (check-equal? (refused "a ! b") '("unrecognized text `!`" 1 3 3))
  (check-equal? (refused "% 5") '("unrecognized text `%`" 1 1 1)))
