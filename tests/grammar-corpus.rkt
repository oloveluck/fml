#lang racket/base

;;; grammar-corpus.rkt — the texts the parser, the tokenizer and the grammars are held to one
;;; another over (tests/descent-test.rkt, tests/lexer-test.rkt, tests/antlr-test.rkt):
;;;   the corpus maps (fhir-test-cases' structure-mapping suite, matchbox's maps, the tutorial);
;;;   every ```fml block of guide.md;
;;;   each corpus map as the printer writes it (fml/print);
;;;   the FHIR inter-version maps, where FML_INTERVERSION names their directory;
;;;   maps generated over every form this package's grammar has (`generated-map`);
;;;   maps derived from HL7's own grammars (`derived-map`: tests/antlr-grammar.rkt's rules);
;;;   texts with one token removed, doubled, swapped with the next or replaced (`broken`,
;;;     `broken-text`);
;;;   sequences of tokens, one of each kind the tokenizer makes (`kinds`), as tokens and as text.

(require racket/file racket/list racket/string racket/runtime-path
         "../parser/token.rkt"
         (submod "../parser/parse.rkt" grammar-tree)
         (only-in "../parser/parse.rkt" parse-fml)
         (only-in "../parser/descent.rkt" descend refused-at)
         (only-in "../print.rkt" fml->text)
         (only-in fhir/result/result ok? ok-value)
         (only-in fhirpath/parser/ast date-lit datetime-lit time-lit)
         "antlr-grammar.rkt")

(provide (all-defined-out))

(define-runtime-path vendor "vendor")
(define-runtime-path guide-file "../guide.md")

;; ---- tokens ----------------------------------------------------------------------------------------
;; text-tokens : string -> (listof Token) | #f   a text's tokens; #f when some of it is no token
(define (text-tokens text)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (tokens-of (regexp-replace* #rx"\r\n" text "\n"))))

;; A Kind is (cons type value): one token of a kind the lexer makes.
(define keywords
  '("map" "uses" "alias" "imports" "let" "group" "extends" "where" "check" "log" "then"
    "conceptmap" "prefix" "unmapped" "for" "share" "single" "types" "type" "source" "queried"
    "target" "produced" "default" "first" "not_first" "last" "not_last" "only_one"
    "implies" "and" "or" "xor" "in" "contains" "is" "as" "div" "mod" "$this" "$index" "$total"))
(define marks
  '("->" "<<" ">>" ".." "<=" ">=" "!=" "!~" "." "[" "]" "(" ")" "," ";" ":" "{" "}" "|" "&" "+" "-"
    "*" "/" "=" "<" ">" "~"))
(define kinds
  (append (list (cons 'METADATA " title = 'x'") (cons 'STRING "s") (cons 'DELIM "d") (cons 'BDELIM "b")
                (cons 'NUMBER "5") (cons 'BOOL #t) (cons 'DATE (date-lit "2020-01-01"))
                (cons 'DATETIME (datetime-lit "2020-01-01T10:00:00Z")) (cons 'TIME (time-lit "10:00"))
                (cons 'EXTERNAL "x") (cons 'IDENTIFIER 'x) (cons 'CALENDAR 'days))
          (for/list ([word (in-list (append keywords marks))]) (cons (string->symbol word) word))))
;; kind : type -> Kind
(define (kind type) (or (assq type kinds) (error 'kind "no token of kind ~a" type)))
(define (kinds-of . types) (map kind types))
;; kind-tokens : (listof Kind) -> (listof Token)   the tokens, ten characters apart on one line
(define (kind-tokens ks)
  (for/list ([k (in-list ks)] [n (in-naturals)])
    (tok (car k) (cdr k) (+ 1 (* 10 n)) 1 (* 10 n) 3)))
;; as-kinds : (listof Token) -> (listof Kind)   a text's tokens as kinds, to place them anew
(define (as-kinds toks) (for/list ([t (in-list toks)]) (cons (tok-type t) (tok-val t))))
;; shown : (listof Kind) -> string
(define (shown ks) (string-join (for/list ([k (in-list ks)]) (format "~a" (cdr k))) " "))


;; ---- the corpora -----------------------------------------------------------------------------------
;; with-unix-lines : string -> string   a text as the parser reads it: `\r\n` as `\n`
(define (with-unix-lines text) (regexp-replace* #rx"\r\n" text "\n"))
(define (map-files dir)
  (sort (for/list ([f (in-directory dir)] #:when (regexp-match? #rx"[.]map$" (path->string f))) f)
        string<? #:key path->string))
(define corpus (map-files vendor))
;; the corpus maps as their files have them (some with Windows line ends), and as the parser reads them
(define corpus-raw-texts (map file->string corpus))
(define corpus-texts (map with-unix-lines corpus-raw-texts))
(define corpus-tokens (map text-tokens corpus-texts))
;; the ```fml blocks of the guide
(define guide-texts (map cadr (regexp-match* #px"```fml\n(.*?)```" (file->string guide-file) #:match-select values)))
;; each corpus map as the printer writes it
(define (printed-texts)
  (for*/list ([text (in-list corpus-raw-texts)]
              [r (in-value (parse-fml text))]
              #:when (ok? r))
    (fml->text (ok-value r))))
;; the inter-version maps, where FML_INTERVERSION names their directory: (cons path text) each
(define (interversion-texts)
  (define dir (getenv "FML_INTERVERSION"))
  (if (and dir (directory-exists? dir))
      (for/list ([f (in-list (map-files dir))]) (cons (path->string f) (with-unix-lines (file->string f))))
      '()))

;; ---- 5: generated maps ------------------------------------------------------------------------------
(define plain-names '("a" "b" "src" "tgt" "item" "v" "x" "Patient"))
(define keyword-names
  '("as" "is" "in" "contains" "where" "check" "log" "first" "last" "single" "share" "default" "div"
    "mod" "source" "target" "map" "uses" "alias" "let" "group" "extends" "conceptmap" "prefix"
    "types" "type" "queried" "produced" "unmapped" "for" "not_first" "not_last" "only_one"))

;; generated-map : pseudo-random-generator -> string   a map over every form of the grammar
(define (generated-map r)
  (define (pick . xs) (list-ref xs (random (length xs) r)))
  (define (one-in n) (zero? (random n r)))
  (define (some n make) (for/list ([k (in-range (add1 (random n r)))]) (make)))
  (define (words . parts) (string-join (filter (lambda (p) (and p (not (equal? p "")))) parts) " "))
  (define (maybe n make) (and (one-in n) (make)))
  (define (plain) (list-ref plain-names (random (length plain-names) r)))
  (define (name)
    (case (random 10 r)
      [(0 1) (list-ref keyword-names (random (length keyword-names) r))]
      [(2) "`a-b`"]
      [(3) (pick "day" "months" (plain))]
      [else (plain)]))
  (define (context) (string-join (some 3 name) "."))
  (define (number) (words (pick "5" "1.5" "0") (maybe 3 (lambda () (cond [(one-in 4) "'kg'"] [(one-in 8) (name)] [else (pick "days" "year" "milliseconds")])))))
  (define (arguments d) (string-append "(" (string-join (for/list ([k (in-range (random 3 r))]) (expr d)) ", ") ")"))
  (define (atom d)
    (case (random 16 r)
      [(0 1 2) (number)]
      [(3) (pick "'text'" "\"quoted\"" "true" "false" "{ }")]
      [(4) (pick "@2020-01-01" "@T10:00" "@2020-01-01T10:00:00Z" "$this" "$index" "%ext")]
      [(5 6) (string-append (name) (arguments (max 0 (sub1 d))))]
      [(8) (pick "%ext" "% ext" "%'e x'" "%`e-x`")]
      [(7) (if (> d 0) (string-append "(" (expr (sub1 d)) ")") (name))]
      [else (name)]))
  (define (postfix d)
    (define tails
      (for/list ([k (in-range (random 3 r))])
        (case (random 5 r)
          [(0) (string-append "." (name) (arguments (max 0 (sub1 d))))]
          [(1) (string-append "[" (expr (max 0 (sub1 d))) "]")]
          [(2) ".$this"]
          [else (string-append "." (name))])))
    (apply string-append (atom d) tails))
  (define (expr d)
    (cond
      [(or (zero? d) (one-in 3)) (words (maybe 6 (lambda () (pick "-" "+" "- -"))) (postfix d))]
      [(one-in 8) (words (expr (sub1 d)) (pick "is" "is" "as") (string-join (some 2 name) ".")
                         ;; what follows a type test and binds tighter than it
                         (maybe 4 (lambda () (pick (words "*" (postfix 0)) (words "+" (postfix 0)) "[0]" ".not()" ".$this" "[0].x" ".not().y * 2"))))]
      [else (words (expr (sub1 d))
                   (pick "implies" "or" "xor" "and" "in" "contains" "=" "!=" "~" "!~" "<=" ">=" "<" ">" "|"
                         "+" "-" "&" "*" "/" "div" "mod")
                   (expr (sub1 d)))]))
  (define (condition) (if (one-in 2) (string-append "(" (expr 2) ")") (expr 1)))
  (define (source)
    (words (context)
           (maybe 5 (lambda () (words ":" (name))))
           (maybe 6 (lambda () (pick "0..1" "1..*" "0 .. 3")))
           (maybe 6 (lambda () (words "default" (string-append "(" (expr 1) ")"))))
           (maybe 5 (lambda () (pick "first" "not_first" "last" "not_last" "only_one")))
           (maybe 2 (lambda () (words "as" (name))))
           (maybe 2 (lambda () (words "where" (condition))))
           (maybe 6 (lambda () (words "as" (name))))
           (maybe 5 (lambda () (words "check" (condition))))
           (maybe 6 (lambda () (words "log" (string-append "(" (expr 1) ")"))))))
  (define (target)
    (if (one-in 5)
        (words (string-append (name) (arguments 1)) (maybe 2 (lambda () (words "as" (name)))))
        (words (context)
               (maybe 2 (lambda () (words "=" (if (one-in 3) (string-append "(" (expr 2) ")") (expr 1)))))
               (maybe 3 (lambda () (words "as" (name))))
               (maybe 4 (lambda () (pick "first" "last" "single" "share" (words "share" (plain))))))))
  (define (rule depth)
    (if (one-in 10)
        (words (context) "->" (context) ":" (string-join (some 2 name) ", ") ";")
        (words (string-join (some 2 source) ", ")
               (maybe 2 (lambda () (words "->" (string-join (some 2 target) ", "))))
               (and (> depth 0)
                    (maybe 3 (lambda ()
                               (if (one-in 2)
                                   (words "then" (block (sub1 depth)))
                                   (words "then" (string-join (some 2 (lambda () (string-append (name) (arguments 1)))) ", ")
                                          (maybe 3 (lambda () (block (sub1 depth)))))))))
               (maybe 3 (lambda () (pick "\"named\"" "'named'" (plain) "type")))
               ";")))
  (define (block depth) (words "{" (string-join (for/list ([k (in-range (random 3 r))]) (rule depth)) " ") "}"))
  (define (group)
    (words "group" (name)
           (string-append "(" (string-join (some 3 (lambda () (words (pick "source" "target") (name) (maybe 2 (lambda () (words ":" (name))))))) ", ") ")")
           (maybe 5 (lambda () (words "extends" (name))))
           (maybe 5 (lambda () (pick "<<types>>" "<<type+>>")))
           (block 2)))
  (define (concept-map)
    (define (code) (pick (name) "\"c\"" "'c'"))
    (words "conceptmap" (pick "\"cm\"" "'cm'") "{"
           (string-join
            (for/list ([k (in-range (random 4 r))])
              (case (random 4 r)
                [(0) (words "prefix" (name) "=" (pick "\"http://s\"" "'http://s'"))]
                [(1) (words "unmapped for" (name) "=" (name))]
                [else (words (name) ":" (code) (pick "==" "=" "!=" "<=" ">=" "-" "~" "<" ">") (name) ":" (code))]))
            " ")
           "}"))
  (define (metadata) (pick "/// url = 'http://x'\n" "/// name = \"m\"\n" "/// just words\n"))
  (string-append
   (apply string-append (for/list ([k (in-range (random 3 r))]) (metadata)))
   (if (one-in 2) (words "map" (pick "\"http://x\"" "`http://x`") "=" (pick "\"m\"" (name)) "\n") "")
   (apply string-append (for/list ([k (in-range (random 2 r))]) (metadata)))
   (string-join
    (for/list ([k (in-range (random 4 r))])
      (case (random 5 r)
        [(0) (concept-map)]
        [(1 2) (words "uses" (pick "\"http://s\"" "`http://s`") (maybe 2 (lambda () (words "alias" (name)))) "as" (pick "source" "queried" "target" "produced"))]
        [(3) (words "imports" "\"http://i\"")]
        [else (words "let" (name) "=" (expr 1) ";")]))
    "\n")
   "\n"
   (string-join (for/list ([k (in-range (random 3 r))]) (group)) "\n")))

;; broken : (listof Kind) pseudo-random-generator -> (listof Kind)   one token removed, doubled,
;; swapped with the next, or replaced by one of another kind
(define (broken ks r)
  (define n (length ks))
  (cond
    [(< n 2) ks]
    [else
     (define k (random (sub1 n) r))
     (define-values (before from) (split-at ks k))
     (case (random 4 r)
       [(0) (append before (cdr from))]
       [(1) (append before (list (car from)) from)]
       [(2) (append before (list (cadr from) (car from)) (cddr from))]
       [else (append before (list (list-ref kinds (random (length kinds) r))) (cdr from))])]))

;; ---- 7: every short sequence of tokens -----------------------------------------------------------------
;; the beginnings the sequences are put after
(define group-open (kinds-of 'group 'IDENTIFIER '|(| 'source 'IDENTIFIER '|)| '|{|))
(define beginnings
  (list (cons "a map" '())
        (cons "a group" (kinds-of 'group))
        (cons "a concept map" (kinds-of 'conceptmap 'DELIM '|{|))
        (cons "a constant" (kinds-of 'let 'IDENTIFIER '=))
        (cons "a rule" group-open)
        (cons "a source" (append group-open (kinds-of 'IDENTIFIER)))
        (cons "a condition" (append group-open (kinds-of 'IDENTIFIER 'where)))
        (cons "a condition's number" (append group-open (kinds-of 'IDENTIFIER 'where 'NUMBER)))
        (cons "a target" (append group-open (kinds-of 'IDENTIFIER '->)))
        (cons "a value" (append group-open (kinds-of 'IDENTIFIER '-> 'IDENTIFIER '=)))
        (cons "a value's number" (append group-open (kinds-of 'IDENTIFIER '-> 'IDENTIFIER '= 'NUMBER)))
        (cons "what a rule goes on to" (append group-open (kinds-of 'IDENTIFIER 'then)))))


;; ---- tokens as text ----------------------------------------------------------------------------------
;; kind-text : Kind -> string   a token of the kind as a map writes it
(define (kind-text k)
  (case (car k)
    [(METADATA) (string-append "///" (cdr k) "\n")]
    [(STRING) "'s'"] [(DELIM) "\"d\""] [(BDELIM) "`b`"] [(NUMBER) "5"] [(BOOL) "true"]
    [(DATE) "@2020-01-01"] [(DATETIME) "@2020-01-01T10:00:00Z"] [(TIME) "@T10:00"]
    [(EXTERNAL) "%x"] [(IDENTIFIER CALENDAR) (symbol->string (cdr k))]
    [else (cdr k)]))
;; kinds-text : (listof Kind) -> string   the tokens as a text, a space between two
(define (kinds-text ks) (string-join (map kind-text ks) " "))

;; broken-text : string (listof Token) pseudo-random-generator -> string   the text with one of its
;; tokens removed, doubled, swapped with the next, or replaced by a token of another kind
(define (broken-text text toks r)
  (define n (length toks))
  (cond
    [(< n 2) text]
    [else
     (define k (random (sub1 n) r))
     (define a (list-ref toks k))
     (define b (list-ref toks (add1 k)))
     (define (start t) (sub1 (tok-offset t)))
     (define (end t) (+ (start t) (tok-span t)))
     (define (slice t) (substring text (start t) (end t)))
     (case (random 4 r)
       [(0) (string-append (substring text 0 (start a)) " " (substring text (end a)))]
       [(1) (string-append (substring text 0 (end a)) " " (slice a) " " (substring text (end a)))]
       [(2) (string-append (substring text 0 (start a)) (slice b) (substring text (end a) (start b)) (slice a) (substring text (end b)))]
       [else (string-append (substring text 0 (start a)) " " (kind-text (list-ref kinds (random (length kinds) r))) " " (substring text (end a)))])]))

;; ---- maps derived from HL7's own grammars -------------------------------------------------------------
;; the rules of the grammar ANTLR is given (tests/antlr-grammar.rkt: mapping.g4 with FHIRPath N1's
;; rules where its stub was), and its keywords
(define official-rules (grammar-rules (combined-grammar)))
(define official-words (grammar-literals official-rules))

;; depth-of : rule-name -> natural   the fewest rules deep a rule's shortest sentence is
(define rule-depths
  (let loop ([depths (hasheq)])
    (define (depth p)
      (cond [(string? p) 0]
            [(symbol? p) (if (assq p official-rules) (let ([d (hash-ref depths p #f)]) (and d (add1 d))) 0)]
            [else (case (car p)
                    [(seq) (let ([ds (map depth (cdr p))]) (and (andmap values ds) (apply max 0 ds)))]
                    [(alt) (let ([ds (filter values (map depth (cdr p)))]) (and (pair? ds) (apply min ds)))]
                    [(opt star) 0]
                    [(plus) (depth (cadr p))])]))
    (define next
      (for/fold ([h depths]) ([r (in-list official-rules)])
        (define d (depth (cdr r)))
        (if (and d (< d (hash-ref h (car r) +inf.0))) (hash-set h (car r) d) h)))
    (if (equal? next depths) depths (loop next))))

;; derived-map : pseudo-random-generator -> string   a sentence of HL7's grammars: a derivation of
;; `structureMap`, each choice made at random and, past a budget of rules, the shortest way
(define (derived-map r)
  (define (pick xs) (list-ref xs (random (length xs) r)))
  (define plain '("a" "b" "src" "tgt" "item" "v" "x" "Patient" "Q1"))
  (define (token name)
    (case name
      [(IDENTIFIER) (pick (append plain '("a_b" "_x")))]
      [(DELIMITEDIDENTIFIER) (pick '("`a-b`" "`http://x`" "`group`"))]
      [(INTEGER) (pick '("5" "0" "12"))]
      [(NUMBER) (pick '("1.5" "0.25"))]
      [(STRING) (pick '("'text'" "'a\\'b'" "'http://s'" "''"))]
      [(BOOL) (pick '("true" "false"))]
      [(DATE) "@2020-01-01"] [(DATETIME) (pick '("@2020-01-01T10:00:00Z" "@2020T"))] [(TIME) "@T10:00"]
      [(EOF) #f]
      [else (error 'derived-map "no text for the token ~a" name)]))
  (define (depth p)
    (cond [(string? p) 0]
          [(symbol? p) (if (assq p official-rules) (add1 (hash-ref rule-depths p)) 0)]
          [else (case (car p)
                  [(seq) (apply max 0 (map depth (cdr p)))]
                  [(alt) (apply min (map depth (cdr p)))]
                  [(opt star) 0]
                  [(plus) (depth (cadr p))])]))
  ;; derive : Part budget -> (listof string)
  (define (derive p budget)
    (cond
      [(string? p) (list p)]
      [(eq? p 'id) (list (pick plain))]                       ; an IDENTIFIER with no underscore
      [(symbol? p)
       (cond [(assq p official-rules) => (lambda (rule) (derive (cdr rule) (sub1 budget)))]
             [else (let ([t (token p)]) (if t (list t) '()))])]
      [else
       (case (car p)
         [(seq) (append* (for/list ([part (in-list (cdr p))]) (derive part budget)))]
         [(alt) (derive (if (> budget 0)
                            (pick (cdr p))
                            (let ([least (apply min (map depth (cdr p)))])
                              (pick (filter (lambda (a) (= (depth a) least)) (cdr p)))))
                        budget)]
         [(opt) (if (and (> budget 0) (zero? (random 2 r))) (derive (cadr p) budget) '())]
         [(star) (if (> budget 0) (append* (for/list ([k (in-range (random 3 r))]) (derive (cadr p) (- budget k)))) '())]
         [(plus) (append* (for/list ([k (in-range (if (> budget 0) (add1 (random 2 r)) 1))]) (derive (cadr p) (- budget k))))])]))
  (string-join (derive 'structureMap (+ 6 (random 8 r))) " "))

;; ---- sequences of tokens after a beginning HL7's grammar has -----------------------------------------
(define official-map-line (kinds-of 'map 'BDELIM '= 'IDENTIFIER))
(define official-group-open (append official-map-line (kinds-of 'group 'IDENTIFIER '|(| 'source 'IDENTIFIER '|,| 'target 'IDENTIFIER '|)| '|{|)))
(define official-beginnings
  (list (cons "a map" '())
        (cons "what follows the map line" official-map-line)
        (cons "a constant" (append official-map-line (kinds-of 'let 'IDENTIFIER '=)))
        (cons "a group" (append official-map-line (kinds-of 'group)))
        (cons "a rule" official-group-open)
        (cons "a source" (append official-group-open (kinds-of 'IDENTIFIER)))
        (cons "a condition" (append official-group-open (kinds-of 'IDENTIFIER 'where '|(|)))
        (cons "a condition's number" (append official-group-open (kinds-of 'IDENTIFIER 'where '|(| 'NUMBER)))
        (cons "a target" (append official-group-open (kinds-of 'IDENTIFIER '->)))
        (cons "a value" (append official-group-open (kinds-of 'IDENTIFIER '-> 'IDENTIFIER '=)))
        (cons "a value's number" (append official-group-open (kinds-of 'IDENTIFIER '-> 'IDENTIFIER '= 'NUMBER)))
        (cons "what a rule goes on to" (append official-group-open (kinds-of 'IDENTIFIER 'then)))))

;; maps-completed : (listof Kind) (listof Kind) natural (listof Kind) -> (listof (listof Kind))
;; every sequence of up to `depth` of the kinds after a beginning that the ending makes a map
(define (maps-completed beginning among depth ending)
  (let each ([sequence beginning] [left depth])
    (define answer (descend (kind-tokens sequence)))
    (cond
      [(or (pair? answer) (= (refused-at answer) (length sequence)))
       (define whole (append sequence ending))
       (append (if (pair? (descend (kind-tokens whole))) (list whole) '())
               (if (> left 0)
                   (append* (for/list ([k (in-list among)]) (each (append sequence (list k)) (sub1 left))))
                   '()))]
      [else '()])))
;; the tokens that matter after a type test
(define type-test-kinds (kinds-of 'IDENTIFIER 'NUMBER '|.| '|(| '|)| '|[| '|]| '* '+ '- 'is 'as '$this '\| 'and '|,|))

;; ---- soups of characters ------------------------------------------------------------------------------
;; one character of each kind the tokenizer tells apart, and a few runs of them that begin tokens
(define soup-characters
  (string->list "aTuZ_05 \n\t'\"`\\/*@:.-+%$!=~<>(){}[],;|&^#é"))
(define soup-pieces
  '("//" "///" "\"\"\"" "/*" "*/" "@2020" "-01" "T10" ":30" ".5" "Z" "+01:00" "$this" "$index" "true" "type" "days" "where" "->" "<<" ".." "\\'" "\\u0041" "% "))
;; character-soup : pseudo-random-generator [(listof char)] -> string   up to forty of them, in any order
(define (character-soup r [more '()])
  (define characters (append more soup-characters))
  (apply string-append
         (for/list ([k (in-range (add1 (random 40 r)))])
           (if (zero? (random 5 r))
               (list-ref soup-pieces (random (length soup-pieces) r))
               (string (list-ref characters (random (length characters) r)))))))
