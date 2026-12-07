#lang racket/base

;;; descent-test.rkt — the parser in use (parser/descent.rkt, written by hand) reads exactly the
;;; published grammar (parser/grammar.rkt: brag's port of the official mapping.g4, with FHIRPath's
;;; cascade inlined).
;;;
;;; For every text below the two are given the same tokens and must give one answer: the same
;;; tree with every placed rule at the same place, or a refusal at the same token (the end of the
;;; map counted as one). The texts:
;;;   1. the corpus maps (fhir-test-cases' structure-mapping suite, matchbox's maps, the tutorial);
;;;   2. every ```fml block of guide.md;
;;;   3. each corpus map as the printer writes it (fml/print);
;;;   4. the FHIR inter-version maps, where FML_INTERVERSION names their directory (they are not
;;;      vendored: `git clone https://github.com/FHIR/interversion`, then its `r4` folder);
;;;   5. maps generated over every form of the grammar, a quarter of them broken;
;;;   6. each corpus map with one token removed, doubled, swapped with the next, or replaced;
;;;   7. EVERY sequence of up to N tokens, one token of each kind the lexer makes, after each of
;;;      twelve beginnings (the start of a map, of a group, of a rule, of a source, a target, an
;;;      expression …). N is 2, or FML_DESCENT_DEPTH (3: 913,007 sequences, twenty minutes);
;;;   8. every map that ends a few tokens after a number or after `share` (below).
;;;
;;; Two forms the grammar reads two ways: a number and the name or 'string' after it (a quantity
;;; with its unit, or the number and the rule's name), and `share` and the name after it (the
;;; rule shared with, or the rule's own name). The parser takes the unit and the shared rule
;;; (descent.rkt's header); section 8 puts every short sequence after a number and after `share`,
;;; and brag's parser answers the same reading for each.

(require rackunit racket/file racket/list racket/string racket/runtime-path
         (only-in brag/support token token-struct-type token-struct-val)
         (only-in "../parser/descent.rkt" descend refused? refused-at)
         (submod "../parser/parse.rkt" grammar-tree)
         (only-in "../parser/parse.rkt" parse-fml)
         (only-in "../print.rkt" fml->text)
         (only-in fhir/result/result ok? ok-value)
         (only-in fhirpath/parser/ast date-lit datetime-lit time-lit))

(define-runtime-path vendor "vendor")
(define-runtime-path guide-file "../guide.md")

;; ---- the law ---------------------------------------------------------------------------------------
;; An Outcome is 'read (both read the tokens: one tree, the same places), 'refused (both refuse
;; them at one token, the end of the map counted as one), or a Difference.
;; A Difference is (difference label what): the text, and what the two answer differently.
(struct difference (label what) #:transparent)

;; places-of : (cons Tree Places) -> (listof (cons rule-name Place))   every placed tree, in order
(define (places-of answer)
  (let walk ([t (car answer)])
    (if (pair? t)
        (append (let ([p (hash-ref (cdr answer) t #f)]) (if p (list (cons (car t) p)) '()))
                (append-map walk t))
        '())))
;; count-of : (listof rule-name) Tree -> natural   how many trees of these rules a tree holds
(define (count-of rules tree)
  (let walk ([t tree])
    (if (pair? t)
        (+ (if (memq (car t) rules) 1 0) (for/sum ([part (in-list t)]) (walk part)))
        0)))

;; agree : (listof Token) string [#:likely 'read|'refused] -> Outcome   the one answer of the
;; parser and of the published grammar's parser, or how they differ
(define (agree toks label #:likely [likely 'read])
  (define hand (descend toks))
  (define published (brag-answer toks #:likely likely))
  (cond
    [(and (pair? hand) (pair? published))
     (cond [(not (equal? (car hand) (car published))) (difference label "the trees differ")]
           [(not (equal? (places-of hand) (places-of published))) (difference label "the trees stood at different places")]
           [else 'read])]
    [(and (refused? hand) (refused? published) (= (refused-at hand) (refused-at published))) 'refused]
    [else (difference label (format "the parser ~a, the published grammar's ~a" (answer-words hand) (answer-words published)))]))
;; answer-words : (cons Tree Places) | Refused -> string
(define (answer-words answer)
  (if (refused? answer) (format "refuses token ~a" (refused-at answer)) "reads it"))

;; tally : (listof Outcome) -> (values read refused)   fails a check when an outcome is a
;; Difference, saying how many there are and the first of them
(define (tally outcomes)
  (define differences (filter difference? outcomes))
  (check-equal? (length differences) 0
                (string-join (for/list ([d (in-list differences)] [k (in-range 5)])
                               (format "~a: ~a" (difference-what d) (difference-label d)))
                             "\n"))
  (values (count (lambda (o) (eq? o 'read)) outcomes)
          (count (lambda (o) (eq? o 'refused)) outcomes)))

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
                (cons 'EXTERNAL "x") (cons 'IDENTIFIER 'x))
          (for/list ([word (in-list (append keywords marks))]) (cons (string->symbol word) word))))
;; kind : type -> Kind
(define (kind type) (or (assq type kinds) (error 'kind "no token of kind ~a" type)))
(define (kinds-of . types) (map kind types))
;; kind-tokens : (listof Kind) -> (listof Token)   the tokens, ten characters apart on one line
(define (kind-tokens ks)
  (for/list ([k (in-list ks)] [n (in-naturals)])
    (token (car k) (cdr k) #:position (+ 1 (* 10 n)) #:line 1 #:column (* 10 n) #:span 3)))
;; as-kinds : (listof Token) -> (listof Kind)   a text's tokens as kinds, to place them anew
(define (as-kinds toks) (for/list ([t (in-list toks)]) (cons (token-struct-type t) (token-struct-val t))))
;; shown : (listof Kind) -> string
(define (shown ks) (string-join (for/list ([k (in-list ks)]) (format "~a" (cdr k))) " "))

;; ---- 1 to 4: the corpora ---------------------------------------------------------------------------
(define (map-files dir)
  (sort (for/list ([f (in-directory dir)] #:when (regexp-match? #rx"[.]map$" (path->string f))) f)
        string<? #:key path->string))
(define corpus (map-files vendor))
(define corpus-tokens (for/list ([f (in-list corpus)]) (text-tokens (file->string f))))

(test-case "1. the corpus maps: the same tree, the same places"
  (check-equal? (length corpus) 58)
  (define outcomes (for/list ([f (in-list corpus)] [toks (in-list corpus-tokens)]) (agree toks (path->string f))))
  (define-values (read refused) (tally outcomes))
  (printf "  corpus maps: ~a read by both to one tree (~a placed rules), ~a refused by both\n"
          read (for/sum ([toks (in-list corpus-tokens)]) (let ([a (descend toks)]) (if (pair? a) (length (places-of a)) 0))) refused)
  (check-equal? read 58))

(test-case "2. the guide's maps"
  (define blocks (map cadr (regexp-match* #px"```fml\n(.*?)```" (file->string guide-file) #:match-select values)))
  (check-true (>= (length blocks) 2))
  (define-values (read refused) (tally (for/list ([b (in-list blocks)]) (agree (text-tokens b) b))))
  (check-equal? read (length blocks)))

(test-case "3. the corpus maps as the printer writes them"
  (define printed
    (for*/list ([f (in-list corpus)]
                [r (in-value (parse-fml (file->string f)))]
                #:when (ok? r))
      (fml->text (ok-value r))))
  (check-equal? (length printed) 58)
  (define-values (read refused) (tally (for/list ([text (in-list printed)]) (agree (text-tokens text) text))))
  (check-equal? read 58))

(test-case "4. the inter-version maps, where they are"
  (define dir (getenv "FML_INTERVERSION"))
  (cond
    [(and dir (directory-exists? dir))
     (define outcomes
       (for*/list ([f (in-list (map-files dir))]
                   [toks (in-value (text-tokens (file->string f)))]
                   #:when toks)
         (agree toks (path->string f))))
     (define-values (read refused) (tally outcomes))
     (printf "  inter-version maps (~a): ~a read by both to one tree, ~a refused by both at one token\n" dir read refused)
     (check-true (> read 300))]
    [else (printf "  inter-version maps: not here (FML_INTERVERSION names their directory)\n")]))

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
      [else (plain)]))
  (define (context) (string-join (some 3 name) "."))
  (define (number) (words (pick "5" "1.5" "0") (maybe 3 (lambda () (cond [(one-in 4) "'kg'"] [(one-in 6) (name)] [else (pick "days" "kg" (plain))])))))
  (define (arguments d) (string-append "(" (string-join (for/list ([k (in-range (random 3 r))]) (expr d)) ", ") ")"))
  (define (atom d)
    (case (random 16 r)
      [(0 1 2) (number)]
      [(3) (pick "'text'" "\"quoted\"" "true" "false" "{ }")]
      [(4) (pick "@2020-01-01" "@T10:00" "@2020-01-01T10:00:00Z" "$this" "$index" "%ext")]
      [(5 6) (string-append (name) (arguments (max 0 (sub1 d))))]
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
      [(or (zero? d) (one-in 3)) (words (maybe 6 (lambda () (pick "-" "+"))) (postfix d))]
      [(one-in 8) (words (expr (sub1 d)) "is" (string-join (some 2 name) "."))]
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

(test-case "5. generated maps, a quarter broken"
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 20261207))
  (define outcomes
    (for/list ([k (in-range 900)])
      (define text (generated-map r))
      (define ks (as-kinds (text-tokens text)))
      (if (zero? (random 4 r))
          (let ([b (broken ks r)]) (agree (kind-tokens b) (shown b) #:likely 'refused))
          (agree (text-tokens text) text))))
  (define-values (read refused) (tally outcomes))
  (printf "  generated maps: ~a read by both to one tree, ~a refused by both at one token\n" read refused)
  (check-true (> read 500))
  (check-true (> refused 150)))

;; ---- 6: the corpus, one token changed -----------------------------------------------------------------
(test-case "6. each corpus map with one token removed, doubled, swapped or replaced"
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 58))
  (define outcomes
    (for*/list ([toks (in-list corpus-tokens)] [k (in-range 10)])
      (define b (broken (as-kinds toks) r))
      (agree (kind-tokens b) (shown b) #:likely 'refused)))
  (define-values (read refused) (tally outcomes))
  (printf "  corpus maps with one token changed: ~a refused by both at one token, ~a still maps and read to one tree\n" refused read)
  (check-equal? (+ read refused) 580)
  (check-true (> refused 400)))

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

;; every-sequence : (listof Kind) (listof Kind) natural pseudo-random-generator -> (listof Outcome)
;; The answers for every sequence of up to `depth` of the kinds after a beginning. A sequence is
;; asked when the one before it could still become a map: once a token is refused, both parsers
;; have stopped, and what follows it changes nothing — which one sequence in eight is asked anyway,
;; with a token more.
(define (every-sequence beginning among depth r)
  (let each ([sequence beginning] [left depth])
    (define outcome (agree (kind-tokens sequence) (shown sequence) #:likely 'refused))
    (define answer (descend (kind-tokens sequence)))
    (define goes-on? (or (pair? answer) (= (refused-at answer) (length sequence))))
    (cons outcome
          (cond
            [(and goes-on? (> left 0))
             (append* (for/list ([k (in-list among)]) (each (append sequence (list k)) (sub1 left))))]
            [(and (not goes-on?) (zero? (random 8 r)))
             (define longer (append sequence (list (list-ref among (random (length among) r)))))
             (list (agree (kind-tokens longer) (shown longer) #:likely 'refused))]
            [else '()]))))

(define depth (let ([d (getenv "FML_DESCENT_DEPTH")]) (or (and d (string->number d)) 2)))

(test-case "7. every sequence of tokens, one of each kind, after each beginning"
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 82))
  (check-equal? (length kinds) 81)
  (define-values (read refused)
    (for/fold ([read 0] [refused 0]) ([b (in-list beginnings)])
      (define-values (more-read more-refused) (tally (every-sequence (cdr b) kinds depth r)))
      (values (+ read more-read) (+ refused more-refused))))
  (printf "  every sequence of up to ~a tokens of ~a kinds after ~a beginnings: ~a asked of both — ~a refused at one token, ~a read to one tree\n"
          depth (length kinds) (length beginnings) (+ read refused) refused read)
  (check-true (> (+ read refused) 30000)))

;; ---- 8: after a number, and after `share` --------------------------------------------------------------
;; the kinds that matter there: names, strings, the keywords that are names and begin something
;; else, a sign
(define after-number-kinds
  (kinds-of 'IDENTIFIER 'STRING 'DELIM 'BDELIM 'NUMBER 'as 'in 'is 'check 'where 'log 'first 'share 'single
            'type 'div '- '|(| '|)| '|.| '|,| '-> 'then))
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

(test-case "8. after a number and after `share`: the unit, the shared rule — brag's reading too"
  (define maps
    (append (maps-completed (append group-open (kinds-of 'IDENTIFIER 'where 'NUMBER)) after-number-kinds 3 (kinds-of '|;| '|}|))
            (maps-completed (append group-open (kinds-of 'IDENTIFIER '-> 'IDENTIFIER '= 'NUMBER)) after-number-kinds 3 (kinds-of '|;| '|}|))
            (maps-completed (append group-open (kinds-of 'IDENTIFIER '-> 'IDENTIFIER 'share)) after-number-kinds 3 (kinds-of '|;| '|}|))
            (maps-completed (append group-open (kinds-of 'IDENTIFIER 'where '|(| 'NUMBER)) after-number-kinds 3 (kinds-of '|)| '|;| '|}|))))
  (define outcomes (for/list ([m (in-list maps)]) (agree (kind-tokens m) (shown m))))
  (define trees (for/list ([m (in-list maps)]) (car (descend (kind-tokens m)))))
  (printf "  maps a number or `share` begins the end of: ~a, each read by both to one tree (~a with a unit after the number, ~a with the rule shared)\n"
          (length maps) (count (lambda (t) (> (count-of '(unit) t) 0)) trees) (count (lambda (t) (> (count-of '(share-id) t) 0)) trees))
  (define-values (read refused) (tally outcomes))
  (check-true (> (length maps) 2000))
  (check-equal? read (length maps))
  ;; the readings taken, as descent.rkt's header says them
  (define (reading text) (car (descend (text-tokens (string-append "group g(source s) { " text " }")))))
  (check-equal? (count-of '(unit rule-name) (reading "s -> t = 5 days;")) 1)              ; the unit, no name
  (check-equal? (count-of '(unit rule-name) (reading "s -> t = 5 'kg';")) 1)
  (check-equal? (count-of '(unit rule-name) (reading "s -> t = 5 days \"n\";")) 2)
  (check-equal? (count-of '(unit salias) (reading "s -> t = 5 as v;")) 1)                 ; a keyword is no unit
  (check-equal? (count-of '(unit target-list-mode) (reading "s -> t = 5 first;")) 1)
  (check-equal? (count-of '(share-id rule-name) (reading "s -> t share x;")) 1)           ; the rule shared, no name
  (check-equal? (count-of '(share-id rule-name) (reading "s -> t share x y;")) 2))
