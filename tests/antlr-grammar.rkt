#lang racket/base

;;; antlr-grammar.rkt — HL7's two grammars as the ONE grammar file ANTLR is given (tests/antlr-test.rkt).
;;;
;;; The official grammar of the mapping language is parser/mapping.g4 (FHIR R5's, vendored
;;; verbatim). It cannot be given to ANTLR as it is, for two reasons:
;;;   it leaves FHIRPath out ("fhirPath : literal // insert reference to FhirPath grammar here");
;;;   it is not a grammar ANTLR 4 reads: one rule has no end, one has no colon, one writes a
;;;     token's characters in a parser rule, and three rules are named by words the tool or the
;;;     Java it writes keep for themselves.
;;; So the grammar ANTLR is asked is MADE here, at test time, from the two vendored files, which
;;; are never edited: mapping.g4 with the repairs of `mapping-edits` (each a text put in the
;;; place of a text, a stated number of times), and, where its stub was, the parser rules of
;;; FHIRPath N1's grammar (tests/vendor/fhirpath-n1/fhirpath.g4: the FHIRPath that R5's mapping
;;; language cites) with the changes of `fhirpath-edits`. FHIRPath's own lexical rules are left
;;; out: mapping.g4 carries its copy of them ("Lexical rules from FhirPath"), and
;;; `lexical-differences` says how the copy differs.
;;;
;;; An Edit is (edit what pattern replacement times): `pattern` (a regexp) stands `times` times
;;; in the text and each is replaced; `what` says why. `apply-edits` fails when a pattern is not
;;; there that many times, so a vendored file that changes is noticed.

(require racket/file racket/list racket/string racket/runtime-path)

(provide combined-grammar mapping-edits fhirpath-edits (struct-out edit)
         lexical-differences grammar-rules grammar-literals)

(define-runtime-path mapping-file "../parser/mapping.g4")
(define-runtime-path fhirpath-file "vendor/fhirpath-n1/fhirpath.g4")

(struct edit (what pattern replacement times))

;; the repairs ANTLR 4.13.2 needs before it reads mapping.g4 at all (its own messages in quotes)
(define mapping-edits
  (list
   (edit "the rule `const` has no end (\"unterminated rule (missing ';')\")"
         #rx"fhirPath ';' // which might just be a literal\n"
         "fhirPath ';' // which might just be a literal\n    ;\n" 1)
   (edit "`const` is a word of the Java that ANTLR writes: the rule is named `constant`"
         #px"(?<!')\\bconst\\b(?!')" "constant" 2)
   (edit "`extends` is a word of the Java that ANTLR writes: the rule is named `extendsClause`"
         #px"(?<!')\\bextends\\b(?!')" "extendsClause" 2)
   (edit "`rule` is a word ANTLR's code keeps: the rule is named `mapRule` (its definition)"
         #px"(?m:^rule\\s*\n(\\s*): ruleSources)" "mapRule\n\\1: ruleSources" 1)
   (edit "… and its one use"
         #rx"'{' rule[*] '}'" "'{' mapRule* '}'" 1)
   (edit "`id` writes a token's characters in a parser rule (\"'A-Za-z' came as a complete surprise to me\"): it is the IDENTIFIER that has no underscore, which is what the characters say"
         #px"\nid\\s*\n\\s*: \\(\\[A-Za-z\\] \\)\\(\\[A-Za-z0-9\\]\\)\\*\\s*\n"
         "\nid\n        : {_input.LT(1).getText().indexOf('_') < 0}? IDENTIFIER\n" 1)
   (edit "DELIMITEDIDENTIFIER has no colon (\"missing COLON\")"
         #rx"DELIMITEDIDENTIFIER\n        '`'" "DELIMITEDIDENTIFIER\n        : '`'" 1)
   (edit "the FHIRPath stub: an expression of FHIRPath's grammar stands where the literal stood"
         #rx": literal       // insert reference to FhirPath grammar here" ": expression" 1)))

;; what is changed in FHIRPath N1's parser rules to stand in mapping.g4
(define fhirpath-edits
  (list
   (edit "four rules have the names of rules of mapping.g4: `literal` is named `fpLiteral`"
         #px"(?<![#'A-Za-z])literal\\b(?!')" "fpLiteral" 2)
   (edit "… `invocation` is `fpInvocation`"
         #px"(?<![#'A-Za-z])invocation\\b(?!')" "fpInvocation" 4)
   (edit "… `paramList` is `fpParamList`"
         #px"(?<![#'A-Za-z])paramList\\b(?!')" "fpParamList" 2)
   (edit "… `identifier` is `fpIdentifier`"
         #px"(?<![#'A-Za-z])identifier\\b(?!')" "fpIdentifier" 6)
   (edit "mapping.g4's lexical rules make `true` and `false` the token BOOL"
         #rx"[(]'true' [|] 'false'[)]" "BOOL" 1)
   (edit "… and a number INTEGER or NUMBER"
         #px"(?<![A-Za-z])NUMBER\\b" "(INTEGER | NUMBER)" 2)))

;; apply-edits : string (listof Edit) -> string
(define (apply-edits text edits)
  (for/fold ([text text]) ([e (in-list edits)])
    (define found (length (regexp-match-positions* (edit-pattern e) text)))
    (unless (= found (edit-times e))
      (error 'antlr-grammar "~a: the text to change stands ~a times, not ~a" (edit-what e) found (edit-times e)))
    (regexp-replace* (edit-pattern e) text (edit-replacement e))))

;; file-text : path -> string   a file's text, its line ends as `\n`
(define (file-text f) (regexp-replace* #rx"\r\n" (file->string f) "\n"))

;; the banner each file puts before its lexical rules
(define banner #rx"/[*]+\n +Lexical rules")

;; fhirpath-parser-rules : -> string   N1's parser rules (from `expression` to its lexical rules), edited
(define (fhirpath-parser-rules)
  (define text (file-text fhirpath-file))
  (define from (car (car (regexp-match-positions #rx"\nexpression\n" text))))
  (define to (car (car (regexp-match-positions banner text))))
  (apply-edits (substring text from to) fhirpath-edits))

;; combined-grammar : -> string   the grammar ANTLR is given, named `mapping` as HL7's is
(define (combined-grammar)
  (define text (apply-edits (file-text mapping-file) mapping-edits))
  (define at (car (car (regexp-match-positions banner text))))
  (string-append (substring text 0 at)
                 "/* ---- FHIRPath N1's parser rules (tests/vendor/fhirpath-n1/fhirpath.g4), put here by tests/antlr-grammar.rkt ---- */\n"
                 (fhirpath-parser-rules)
                 "\n"
                 (substring text at)))

;; ---- the two files' lexical rules ------------------------------------------------------------------
;; without-comments : string -> string   a grammar's text with its comments out; a quoted text
;; and a set of characters are read whole (`'//'` and `'/*'` are no comments)
(define (without-comments text)
  (define n (string-length text))
  (define out (open-output-string))
  (let loop ([i 0])
    (when (< i n)
      (define c (string-ref text i))
      (define (through close)                                ; to the closing character, escapes skipped
        (let find ([j (add1 i)])
          (cond [(>= j n) n]
                [(char=? (string-ref text j) #\\) (find (+ j 2))]
                [(char=? (string-ref text j) close) (add1 j)]
                [else (find (add1 j))])))
      (cond
        [(char=? c #\') (let ([j (through #\')]) (write-string (substring text i j) out) (loop j))]
        [(char=? c #\[) (let ([j (through #\])]) (write-string (substring text i j) out) (loop j))]
        [(and (char=? c #\/) (< (add1 i) n) (char=? (string-ref text (add1 i)) #\/))
         (loop (let find ([j i]) (if (or (>= j n) (char=? (string-ref text j) #\newline)) j (find (add1 j)))))]
        [(and (char=? c #\/) (< (add1 i) n) (char=? (string-ref text (add1 i)) #\*))
         (loop (cond [(regexp-match-positions #rx"[*]/" text (+ i 2)) => (lambda (m) (cdr (car m)))] [else n]))]
        [else (write-char c out) (loop (add1 i))])))
  (get-output-string out))

;; lexical-rules : string -> (listof (cons name body))   the token rules after a file's banner,
;; each body with its comments out and its spaces removed
(define (lexical-rules text)
  (define lexical (without-comments (substring text (cdr (car (regexp-match-positions #rx"Lexical rules[^\n]*\n[*]+/" text))))))
  (for/list ([m (in-list (regexp-match* #px"(?:fragment\\s+)?([A-Z_]+)\\s*:((?:'(?:[^'\\\\]|\\\\.)*'|\\[(?:[^\\]\\\\]|\\\\.)*\\]|[^;'\\[])*);" lexical #:match-select values))])
    (cons (cadr m) (regexp-replace* #px"\\s+" (caddr m) ""))))

;; lexical-differences : -> (listof (list name mapping's-body|#f fhirpath's-body|#f))
;; the token rules the two files do not write alike (mapping.g4's as repaired)
(define (lexical-differences)
  (define ours (lexical-rules (apply-edits (file-text mapping-file) mapping-edits)))
  (define theirs (lexical-rules (file-text fhirpath-file)))
  (define names (remove-duplicates (append (map car ours) (map car theirs))))
  (for*/list ([n (in-list names)]
              [a (in-value (cond [(assoc n ours) => cdr] [else #f]))]
              [b (in-value (cond [(assoc n theirs) => cdr] [else #f]))]
              #:unless (equal? a b))
    (list n a b)))

;; ---- the grammar's rules, read back (for texts derived from it) ------------------------------------
;; A Part is a string (a keyword or mark, as it is written in a text), a symbol in CAPITALS (a
;; token), another symbol (a rule), (seq Part …), (alt Part …), (opt Part), (star Part), (plus Part).
;; grammar-rules : string -> (listof (cons rule-name Part))   the parser rules of a grammar's text
(define (grammar-rules text)
  ;; the rules before the lexical rules, and the parser rules that stand among those (`id`)
  (define at (car (car (regexp-match-positions banner text))))
  (define among (regexp-match* #px"\n[a-z][A-Za-z]*\\s*:[^;]*;" (without-comments (substring text at))))
  (define bare (apply string-append (without-comments (substring text 0 at)) among))
  (define tokens
    (regexp-match* #px"'(?:[^'\\\\]|\\\\.)*'|\\{[^}]*\\}\\?|#\\s*[A-Za-z]+|[A-Za-z_][A-Za-z0-9_]*|[():;|?*+]" bare))
  ;; drop `grammar name ;`, predicates and labels
  (define toks
    (let ([ts (filter (lambda (t) (not (regexp-match? #rx"^[{#]" t))) tokens)])
      (if (equal? (car ts) "grammar") (cdddr ts) ts)))
  (define (literal t) (regexp-replace* #rx"\\\\(.)" (substring t 1 (sub1 (string-length t))) "\\1"))
  (let rules ([ts toks] [acc '()])
    (cond
      [(null? ts) (reverse acc)]
      [else
       (define name (string->symbol (car ts)))
       (unless (equal? (cadr ts) ":") (error 'grammar-rules "no colon after ~a" name))
       ;; alternatives : tokens -> (values Part tokens)
       (define (alternatives ts)
         (let loop ([ts ts] [alts '()])
           (define-values (s rest) (sequence ts))
           (if (and (pair? rest) (equal? (car rest) "|"))
               (loop (cdr rest) (cons s alts))
               (values (let ([all (reverse (cons s alts))]) (if (null? (cdr all)) (car all) (cons 'alt all))) rest))))
       (define (sequence ts)
         (let loop ([ts ts] [parts '()])
           (cond
             [(or (null? ts) (member (car ts) '("|" ")" ";")))
              (values (if (and (pair? parts) (null? (cdr parts))) (car parts) (cons 'seq (reverse parts))) ts)]
             [else
              (define-values (atom rest)
                (cond [(equal? (car ts) "(")
                       (let-values ([(inner rest) (alternatives (cdr ts))]) (values inner (cdr rest)))]
                      [(regexp-match? #rx"^'" (car ts)) (values (literal (car ts)) (cdr ts))]
                      [else (values (string->symbol (car ts)) (cdr ts))]))
              (define-values (part after)
                (cond [(and (pair? rest) (equal? (car rest) "?")) (values (list 'opt atom) (cdr rest))]
                      [(and (pair? rest) (equal? (car rest) "*")) (values (list 'star atom) (cdr rest))]
                      [(and (pair? rest) (equal? (car rest) "+")) (values (list 'plus atom) (cdr rest))]
                      [else (values atom rest)]))
              (loop after (cons part parts))])))
       (define-values (body rest) (alternatives (cddr ts)))
       (unless (and (pair? rest) (equal? (car rest) ";")) (error 'grammar-rules "the rule ~a does not end" name))
       (rules (cdr rest) (cons (cons name body) acc))])))

;; grammar-literals : (listof (cons rule-name Part)) -> (listof string)   every keyword and mark
(define (grammar-literals rules)
  (remove-duplicates
   (let walk ([p (map cdr rules)])
     (cond [(string? p) (list p)]
           [(pair? p) (append-map walk (if (symbol? (car p)) (cdr p) p))]
           [else '()]))))

(module+ main
  (display (combined-grammar)))

(module+ test
  (require rackunit)
  ;; the edits apply (each text stands as often as said) and the stub is gone
  (define g (combined-grammar))
  (check-false (regexp-match? #rx"insert reference to FhirPath" g))
  (check-true (regexp-match? #rx"fhirPath\n    : expression" g))
  ;; mapping.g4's copy of FHIRPath's lexical rules against FHIRPath N1's own: what differs
  (check-equal? (map car (lexical-differences)) '("BOOL" "INTEGER" "NUMBER" "ESC"))
  ;; the rules read back: every rule of both files, and a rule's shape
  (define rules (grammar-rules g))
  (check-equal? (length rules) 57)
  (check-equal? (cdr (assq 'id rules)) 'IDENTIFIER)
  (check-equal? (cdr (assq 'mapId rules)) '(seq "map" url "=" identifier))
  (check-equal? (cdr (assq 'parameters rules)) '(seq "(" parameter (plus (seq "," parameter)) ")"))
  (check-equal? (cdr (assq 'quantity rules)) '(seq (alt INTEGER NUMBER) (opt unit)))
  (check-true (and (member "type+" (grammar-literals rules)) (member "milliseconds" (grammar-literals rules)) #t)))
