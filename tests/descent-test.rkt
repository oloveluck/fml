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
;;; Two forms the grammar reads two ways: a number and the calendar word or 'string' after it (a
;;; quantity with its unit, or the number and the rule's name), and `share` and the name after it (the
;;; rule shared with, or the rule's own name). The parser takes the unit and the shared rule
;;; (descent.rkt's header); section 8 puts every short sequence after a number and after `share`,
;;; and brag's parser answers the same reading for each.

(require rackunit racket/list racket/string
         "../parser/token.rkt"
         (only-in "../parser/descent.rkt" descend refused? refused-at)
         (submod "../parser/parse.rkt" grammar-tree)
         "grammar-corpus.rkt")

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

;; ---- 1 to 4: the corpora (tests/grammar-corpus.rkt has them) ---------------------------------------
(test-case "1. the corpus maps: the same tree, the same places"
  (check-equal? (length corpus) 58)
  (define outcomes (for/list ([f (in-list corpus)] [toks (in-list corpus-tokens)]) (agree toks (path->string f))))
  (define-values (read refused) (tally outcomes))
  (printf "  corpus maps: ~a read by both to one tree (~a placed rules), ~a refused by both\n"
          read (for/sum ([toks (in-list corpus-tokens)]) (let ([a (descend toks)]) (if (pair? a) (length (places-of a)) 0))) refused)
  (check-equal? read 58))

(test-case "2. the guide's maps"
  (define blocks guide-texts)
  (check-true (>= (length blocks) 2))
  (define-values (read refused) (tally (for/list ([b (in-list blocks)]) (agree (text-tokens b) b))))
  (check-equal? read (length blocks)))

(test-case "3. the corpus maps as the printer writes them"
  (define printed (printed-texts))
  (check-equal? (length printed) 58)
  (define-values (read refused) (tally (for/list ([text (in-list printed)]) (agree (text-tokens text) text))))
  (check-equal? read 58))

(test-case "4. the inter-version maps, where they are"
  (define maps (interversion-texts))
  (cond
    [(pair? maps)
     (define outcomes
       (for*/list ([m (in-list maps)]
                   [toks (in-value (text-tokens (cdr m)))]
                   #:when toks)
         (agree toks (car m))))
     (define-values (read refused) (tally outcomes))
     (printf "  inter-version maps (~a): ~a read by both to one tree, ~a refused by both at one token\n" (getenv "FML_INTERVERSION") read refused)
     (check-true (> read 300))]
    [else (printf "  inter-version maps: not here (FML_INTERVERSION names their directory)\n")]))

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
  (check-equal? (length kinds) 82)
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
  (kinds-of 'IDENTIFIER 'CALENDAR 'STRING 'DELIM 'BDELIM 'NUMBER 'as 'in 'is 'check 'where 'log 'first 'share 'single
            'type 'div '- '|(| '|)| '|.| '|,| '-> 'then))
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


;; ---- 9: after a type test -----------------------------------------------------------------------------
;; What follows a type test and binds tighter than it applies to the test (grammar.rkt's
;; `type-postfix`, `type-product`, `type-sum`), and at the top of an OPEN expression `as` is no
;; operator. Every sequence of up to four of the tokens that matter there after `x is T`, in a
;; condition in parentheses, in one without, and in a transform — each that makes a map.
(test-case "9. after a type test, closed and open: the same tree"
  (define maps
    (append (maps-completed (append group-open (kinds-of 'IDENTIFIER 'where '|(| 'IDENTIFIER 'is 'IDENTIFIER)) type-test-kinds 4 (kinds-of '|)| '|;| '|}|))
            (maps-completed (append group-open (kinds-of 'IDENTIFIER 'where 'IDENTIFIER 'is 'IDENTIFIER)) type-test-kinds 3 (kinds-of '|;| '|}|))
            (maps-completed (append group-open (kinds-of 'IDENTIFIER '-> 'IDENTIFIER '= 'IDENTIFIER 'is 'IDENTIFIER)) type-test-kinds 3 (kinds-of '|;| '|}|))))
  (define-values (read refused) (tally (for/list ([m (in-list maps)]) (agree (kind-tokens m) (shown m)))))
  (define trees (for/list ([m (in-list maps)]) (car (descend (kind-tokens m)))))
  (printf "  maps a type test begins the end of: ~a, each read by both to one tree (~a with something applied to the test)\n"
          (length maps) (count (lambda (t) (regexp-match? #rx"[(](?:postfix|multiplicative|additive)-expr [(]type-expr" (format "~s" t))) trees))
  (check-true (> (length maps) 1500))
  (check-equal? read (length maps))
  (define (rule text) (cadddr (cadr (car (descend (text-tokens (string-append "group g(source s) { " text " }")))))))
  (define (has? text pattern) (regexp-match? pattern (format "~s" (rule text))))
  ;; a product, a sum, an index, a function after a test apply to the test; a name is the type's
  (check-true (has? "s where (a is T * b) -> t;" #rx"[(]multiplicative-expr [(]type-expr .*\"is\" [(]type-spec [(]identifier T[)][)][)] \"[*]\""))
  (check-true (has? "s where (a is T + b * c) -> t;" #rx"[(]additive-expr [(]type-expr .*[)] \"[+]\" [(]multiplicative-expr .* \"[*]\""))
  (check-true (has? "s where (a is T[0].b) -> t;" #rx"[(]postfix-expr [(]type-expr .*[)] [(]postfix-tail [(]indexer .*[(]postfix-tail [(]invocation [(]member"))
  (check-true (has? "s where (a is T.b.f()) -> t;" #rx"[(]type-spec [(]identifier T[)] [(]identifier b[)][)][)] [(]postfix-tail [(]invocation [(]function-call [(]identifier f"))
  ;; `as`: FHIRPath's in brackets, the variable's name after an open expression
  (check-true (has? "s where (a as T) -> t;" #rx"\"as\" [(]type-spec"))
  (check-true (has? "s where a as T -> t;" #rx"[(]salias [(]identifier T"))
  (check-true (has? "s -> t = a as v;" #rx"[(]salias [(]identifier v"))
  (check-true (has? "s -> t = (a as T) as v;" #rx"\"as\" [(]type-spec [(]identifier T.*[(]salias [(]identifier v")))
