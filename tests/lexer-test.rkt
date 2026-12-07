#lang racket/base

;;; lexer-test.rkt — the tokenizer in use (parser/lexer.rkt, written by hand) makes exactly the
;;; tokens the published token rules make (parser/lexer-rules.rkt: a lexer generated from them).
;;;
;;; For every text below the two give one answer: the same tokens — type, value, line, column,
;;; position, span — or the same lex error, word for word, at the same place. The texts:
;;;   1. the corpus maps as their files have them (some with Windows line ends), and with every
;;;      line end as `\n`, as `\r\n` and as `\r`; the guide's maps; the corpus maps as printed;
;;;      the inter-version maps, where FML_INTERVERSION names them;
;;;   2. generated maps, maps derived from HL7's grammars, and each with one token changed;
;;;   3. soups of characters, among them `\r`, a form feed and a letter that is not ASCII's;
;;;   4. EVERY string of up to four characters over one character of each kind the tokenizer
;;;      tells apart (1,082,401 strings), and of up to five over the eleven that begin or end the
;;;      tokens of more than one character;
;;;   5. every sequence of up to four of the pieces a date or a time is made of, of up to five of
;;;      the pieces of a `///` line and its markdown, and of up to five of what may stand after a
;;;      `%`.
;;; And reading a map, or refusing one, loads neither the rules' module nor the lexer generator
;;; (tests/kept-module-test.rkt, 6).

(require rackunit racket/list racket/string
         "../parser/token.rkt"
         (only-in "../parser/lexer.rkt" tokenize)
         (only-in "../parser/lexer-rules.rkt" rule-tokens)
         (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic-message diagnostic-phase diagnostic-loc
                  loc-line loc-column loc-position)
         "grammar-corpus.rkt")

;; An Answer is (listof Token), or (list 'no-token message line column position).
;; answer : (string -> (listof Token)) string -> Answer
(define (answer lexer text)
  (with-handlers ([exn:fail:diagnostic?
                   (lambda (e)
                     (define d (exn:fail:diagnostic-diagnostic e))
                     (list 'no-token (diagnostic-phase d) (diagnostic-message d)
                           (loc-line (diagnostic-loc d)) (loc-column (diagnostic-loc d)) (loc-position (diagnostic-loc d))))])
    (lexer text)))

;; same : (listof string) -> (values tokens-count refused-count)   fails a check when the two
;; answers for a text differ, saying how many do and the first of them
(define (same texts)
  (define-values (tokens refused differences)
    (for/fold ([tokens 0] [refused 0] [differences '()]) ([text (in-list texts)])
      (define hand (answer tokenize text))
      (define rules (answer rule-tokens text))
      (cond [(not (equal? hand rules)) (values tokens refused (cons (list text hand rules) differences))]
            [(and (pair? hand) (eq? (car hand) 'no-token)) (values tokens (add1 refused) differences)]
            [else (values (+ tokens (length hand)) refused differences)])))
  (check-equal? (length differences) 0
                (string-join
                 (for/list ([d (in-list (reverse differences))] [k (in-range 5)])
                   (define (shown a) (let ([s (format "~s" a)]) (if (> (string-length s) 300) (string-append (substring s 0 300) "…") s)))
                   (define first-difference
                     (if (and (list? (cadr d)) (list? (caddr d)) (not (eq? (car (append (cadr d) '(#f))) 'no-token)) (not (eq? (car (append (caddr d) '(#f))) 'no-token)))
                         (for/first ([a (in-list (append (cadr d) '(#f)))] [b (in-list (append (caddr d) '(#f)))] #:unless (equal? a b)) (format "the tokenizer's ~s, the rules' ~s" a b))
                         (format "the tokenizer ~a, the rules ~a" (shown (cadr d)) (shown (caddr d)))))
                   (format "~s: ~a" (let ([t (car d)]) (if (> (string-length t) 120) (string-append (substring t 0 120) "…") t)) first-difference))
                 "\n"))
  (values tokens refused))

;; every : (listof string) natural -> (listof string)   every sequence of up to `most` of the pieces
(define (every pieces most)
  (let loop ([level '("")] [k 0] [all '("")])
    (if (= k most)
        all
        (let ([next (for*/list ([s (in-list level)] [p (in-list pieces)]) (string-append s p))])
          (loop next (add1 k) (append all next))))))

(define (with-line-ends text end) (regexp-replace* #rx"\r\n|\r|\n" text end))

(test-case "1. the corpora, with every kind of line end"
  (define texts
    (append corpus-raw-texts
            corpus-texts
            (for/list ([t (in-list corpus-texts)]) (with-line-ends t "\r\n"))
            (for/list ([t (in-list corpus-texts)]) (with-line-ends t "\r"))
            (for/list ([t (in-list corpus-texts)]) (regexp-replace* #rx"  " t "\t"))
            guide-texts
            (printed-texts)
            (map cdr (interversion-texts))
            (for/list ([m (in-list (interversion-texts))]) (with-line-ends (cdr m) "\r\n"))))
  (define-values (tokens refused) (same texts))
  (printf "  the corpora: ~a texts (the corpus maps as their files are and with \\n, \\r\\n and \\r line ends and with tabs; the guide's; the printed; ~a inter-version maps and the same with \\r\\n), ~a tokens the same, ~a texts with the same lex error\n"
          (length texts) (length (interversion-texts)) tokens refused)
  (check-true (> tokens (if (pair? (interversion-texts)) 250000 30000))))

(test-case "2. generated maps, maps derived from HL7's grammars, and each with one token changed"
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 20261207))
  (define generated (for/list ([k (in-range 900)]) (generated-map r)))
  (define derived (for/list ([k (in-range 600)]) (derived-map r)))
  (define changed
    (for*/list ([text (in-list (append corpus-texts generated derived))] [toks (in-value (text-tokens text))] #:when toks)
      (broken-text text toks r)))
  (define-values (tokens refused) (same (append generated derived changed)))
  (printf "  generated, derived and changed maps: ~a texts, ~a tokens the same, ~a texts with the same lex error\n"
          (+ (length generated) (length derived) (length changed)) tokens refused)
  (check-true (> tokens 300000)))

(test-case "3. soups of characters"
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 7))
  (define soups (for/list ([k (in-range 20000)]) (character-soup r '(#\return #\page #\u3bb #\U1F600))))
  (define-values (tokens refused) (same soups))
  (printf "  soups of characters: ~a texts, ~a tokens the same, ~a texts with the same lex error\n" (length soups) tokens refused)
  (check-true (> refused 10000)))

;; one character of each kind the tokenizer tells apart: a letter (a hex digit too), the letters
;; a time and a zone are marked by, the `u` of an escape, the underscore, a digit, the four
;; spaces, the three quotes, the backslash, the characters that begin a comment, a date, a
;; mark of two characters, an external constant, a special variable, a mark of one character,
;; a character that begins nothing, one that is not ASCII's, and a form feed
(define kinds-of-character (map string (string->list "aTZu_0 \n\r\t'\"`\\/*@:.-+%$!=~<>(^é\f")))
;; … and those that begin or end the tokens of more than one character
(define core-characters (map string (string->list "a0 \n'\"`\\/*%")))

(test-case "4. every short string"
  (define short (every kinds-of-character 4))
  (define-values (tokens refused) (same short))
  (define longer (every core-characters 5))
  (define-values (more-tokens more-refused) (same longer))
  (printf "  every string of up to 4 of ~a kinds of character: ~a strings, ~a with the same lex error; of up to 5 of ~a: ~a strings, ~a with the same lex error\n"
          (length kinds-of-character) (length short) refused (length core-characters) (length longer) more-refused)
  (check-equal? (length short) (+ 1 32 (* 32 32) (* 32 32 32) (* 32 32 32 32)))
  (check-equal? (length longer) (for/sum ([k (in-range 6)]) (expt 11 k))))

(test-case "5. every short sequence of the pieces of a date, of a metadata line, of an external constant"
  (define dates (every '("@" "2020" "20" "-01" "-1" "T" "10" "1" ":30" ":3" ".5" "." "Z" "+01:00" "+01" " ") 4))
  (define metadata (every '("///" "//" "\"\"\"" "\"" "\n" "\r\n" "a = " " " "map `u` = n " "x ") 5))
  (define externals (every '("%" " " "\n" "//" "/*" "*/" "a" "'" "`" "\\" "where") 5))
  (define-values (date-tokens date-refused) (same dates))
  (define-values (metadata-tokens metadata-refused) (same metadata))
  (define-values (external-tokens external-refused) (same externals))
  (printf "  every sequence of up to 4 pieces of a date or time: ~a (~a with the same lex error); of up to 5 of a `///` line: ~a (~a); of up to 5 of an external constant: ~a (~a)\n"
          (length dates) date-refused (length metadata) metadata-refused (length externals) external-refused)
  (check-true (> (+ (length dates) (length metadata) (length externals)) 300000)))
