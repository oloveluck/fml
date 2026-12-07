#lang racket/base

;;; antlr-test.rkt — HL7's own grammar files given to ANTLR itself, and the parser in use
;;; (parser/descent.rkt, written by hand) held to what ANTLR's lexer and parser say.
;;;
;;; Run where the environment variable FML_ANTLR names ANTLR 4's complete jar
;;; (antlr-4.13.2-complete.jar) and `java` and `javac` are on the PATH; otherwise it says so and
;;; checks nothing.
;;;
;;; The grammar ANTLR is given is made by tests/antlr-grammar.rkt from the two vendored files:
;;; mapping.g4 repaired where ANTLR cannot read it, FHIRPath N1's parser rules where its stub
;;; was. tests/antlr/Check.java only runs the generated lexer and parser and prints; everything
;;; that decides is here.
;;;
;;; This package reads MORE than mapping.g4 writes, on purpose: the specification is two
;;; documents that disagree (its text and the g4) and both are read, and some forms are read
;;; beyond both (CLAUDE.md, "The specified language"; parser/grammar.rkt's header). So the law is
;;; not one verdict for every text. It is, over the texts of tests/grammar-corpus.rkt:
;;;
;;;   1. SUBSET. Every text ANTLR's lexer and parser read, the parser in use reads.
;;;   2. NESTING. A text both read is nested the same way: which source, target, condition and
;;;      dependent belongs to which rule, and every operator of an expression with the same
;;;      operands. One form is read otherwise, by decision, and is counted: `share` and the name
;;;      after it (`share-names-a-rule`, below).
;;;   3. CLASSES. A text the parser reads and ANTLR refuses is refused by ANTLR at a token that
;;;      stands, in the parser's reading, in one of the forms `classes` names — each a form the
;;;      documents say is read beyond the g4. A text under no class fails the test.
;;;   4. REFUSALS. A text both refuse: the parser never refuses BEFORE ANTLR does (ANTLR going
;;;      on where the parser stopped would be a sentence of the g4 begun and not read). Where the
;;;      parser goes on further it is in one of the forms above, and the count is said.
;;;   5. TOKENS. Where the tokenizer makes only tokens HL7's lexer has, ANTLR's lexer cuts the
;;;      text at the same places into the same kinds (`as-official` says how the kinds map).

(require rackunit racket/list racket/string racket/file racket/port racket/system racket/match racket/runtime-path
         "../parser/token.rkt"
         (only-in "../parser/descent.rkt" descend refused? refused-at)
         (submod "../parser/parse.rkt" grammar-tree)
         (only-in "../parser/parse.rkt" parse-fml)
         (only-in "../error.rkt" fml-error-diagnostic)
         (only-in fhir/result/result ok? err-error)
         (only-in fhir/diagnostic diagnostic-loc diagnostic-phase loc-position)
         "antlr-grammar.rkt" "grammar-corpus.rkt")

(define-runtime-path bridge "antlr/Check.java")

(define jar (getenv "FML_ANTLR"))
(define java (find-executable-path "java"))
(define javac (find-executable-path "javac"))

;; run : path string … -> (values exit-code output)   a program run with no JVM chatter, its two
;; outputs as one text
(define (run program . args)
  (define out (open-output-string))
  (define code
    (parameterize ([current-output-port out] [current-error-port out]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "JAVA_TOOL_OPTIONS" "")
      (apply system*/exit-code program args)))
  (values code (string-join (filter (lambda (l) (not (regexp-match? #rx"^Picked up " l))) (string-split (get-output-string out) "\n")) "\n")))

;; ---- what ANTLR says ----------------------------------------------------------------------------------
;; An Asked is what ANTLR said of one text: (asked lex-error syntax-errors refused-at tree tokens):
;; lex-error the offset of the first text no lexer rule takes, or #f; refused-at the offset of the
;; token its parser's first syntax error is at, 'end, or #f; the tree as Check.java prints it,
;; read; the tokens as (list type start end), end the offset after the token.
(struct asked (lex-error syntax-errors refused-at tree tokens))

;; ask : (listof string) -> (listof Asked)   ANTLR's lexer and parser over the texts
(define (ask texts)
  (define work (make-temporary-file "fml-antlr-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (display-to-file (combined-grammar) (build-path work "mapping.g4"))
     (copy-file bridge (build-path work "Check.java"))
     (display-to-file (string-join texts "\u0001") (build-path work "texts"))
     (parameterize ([current-directory work])
       (define-values (tool-code tool-said) (run java "-jar" jar "mapping.g4"))
       (test-case "ANTLR reads the grammar made of HL7's two files, with no error and no warning"
         (check-equal? (list tool-code tool-said) (list 0 "")))
       (define-values (javac-code javac-said)
         (apply run javac "-cp" jar "-d" "classes" (for/list ([f (in-list (directory-list work))] #:when (regexp-match? #rx"[.]java$" (path->string f))) (path->string f))))
       (check-equal? javac-code 0 javac-said)
       (define-values (code said) (run java "-Xss64m" "-cp" (format "~a:classes" jar) "Check" "texts"))
       (check-equal? code 0 (if (> (string-length said) 2000) (substring said 0 2000) said))
       (for/list ([line (in-list (string-split said "\n"))])
         (define m (regexp-match #px"^\\d+\t([^\t]+)\t(\\d+)\t([^\t]+)\t([^\t]*)\t([^\t]*)$" line))
         (asked (and (not (equal? (cadr m) "-")) (string->number (cadr m)))
                (string->number (caddr m))
                (cond [(equal? (cadddr m) "-") #f] [(equal? (cadddr m) "end") 'end] [else (string->number (cadddr m))])
                (read (open-input-string (list-ref m 4)))
                (for/list ([t (in-list (string-split (list-ref m 5)))])
                  (define parts (regexp-match #px"^(.*):(\\d+):(\\d+)$" t))
                  (list (cadr parts) (string->number (caddr parts)) (add1 (string->number (cadddr parts)))))))))
   (lambda () (delete-directory/files work))))

;; a place in a text: an offset, or 'end
(define (place<? a b) (and (not (eq? a 'end)) (or (eq? b 'end) (< a b))))
;; asked-reads? : Asked -> boolean   ANTLR's lexer took all of the text and its parser read it
(define (asked-reads? a) (and (not (asked-lex-error a)) (zero? (asked-syntax-errors a))))
;; asked-stops : Asked -> place | #f   where ANTLR first refuses the text: text that is no token,
;; or the token its parser cannot take, whichever comes first
(define (asked-stops a)
  (define lex (asked-lex-error a))
  (define syntax (and (positive? (asked-syntax-errors a)) (asked-refused-at a)))
  (cond [(and lex syntax) (if (place<? syntax lex) syntax lex)]
        [else (or lex syntax)]))

;; ---- what the parser in use says ----------------------------------------------------------------------
;; An Ours is (ours tokens lex-error answer stops): the text's tokens (up to text that is no
;; token), the offset of such text or #f, the parser's answer for the tokens (a tree and its
;; places, or a Refused), and where the text is first refused — #f when `parse-fml` reads it.
(struct ours (tokens lex-error answer stops))

(define (start-of t) (sub1 (tok-offset t)))
(define (end-of t) (+ (start-of t) (tok-span t)))

;; ours-of : string -> Ours
(define (ours-of text)
  (define r (parse-fml text))
  (define d (and (not (ok? r)) (fml-error-diagnostic (err-error r))))
  (define lex (and d (eq? (diagnostic-phase d) 'lex) (sub1 (loc-position (diagnostic-loc d)))))
  (define toks (tokens-of (if lex (substring text 0 lex) text)))
  (define answer (descend toks))
  (define (at k) (if (= k (length toks)) 'end (start-of (list-ref toks k))))
  (ours toks lex answer
        (cond [(ok? r) #f]
              [lex (if (and (refused? answer) (< (refused-at answer) (length toks))) (at (refused-at answer)) lex)]
              [(refused? answer) (at (refused-at answer))]
              ;; the parser read the tokens and the lowering refuses the map (a cardinality that is no whole number)
              [else (let ([l (diagnostic-loc d)]) (if (and l (loc-position l)) (sub1 (loc-position l)) 'end))])))

;; ---- 5. tokens: the tokenizer's, as HL7's lexer names and cuts them -----------------------------------
;; as-official : (listof Token) string -> (listof (list type start end)) | symbol   the tokens
;; ANTLR's lexer should make of a text the tokenizer made these of; or, when one of them is a
;; token HL7's lexer has not, which: 'double-quoted, 'metadata (the specification's text has
;; them, mapping.g4 does not), 'escaped-backtick (a backslash before a backtick in a `delimited
;; identifier` escapes it here, as in FHIRPath's own grammar; mapping.g4's copy of FHIRPath's
;; escapes lists `\"` where FHIRPath lists the backtick).
;; How the kinds map: a word that is a keyword of HL7's grammars by its own text, any other word
;; IDENTIFIER (`conceptmap`, `prefix`, `unmapped`, `for` and `type` are keywords here alone; the
;; calendar words are keywords there alone); a number INTEGER or NUMBER; `type` and the `+` next
;; to it the one token `type+`; a `%constant` the `%` and what follows it.
(define (as-official toks text)
  (define (word-type word) (if (member word official-words) word "IDENTIFIER"))
  (let loop ([toks toks] [acc '()])
    (cond
      [(null? toks) (reverse acc)]
      [else
       (define t (car toks))
       (define a (start-of t))
       (define z (end-of t))
       (define slice (substring text a z))
       (define (one type) (loop (cdr toks) (cons (list type a z) acc)))
       (case (tok-type t)
         [(DELIM) 'double-quoted]
         [(METADATA) 'metadata]
         [(IDENTIFIER CALENDAR) (one (word-type slice))]
         [(NUMBER) (one (if (regexp-match? #rx"[.]" slice) "NUMBER" "INTEGER"))]
         [(STRING) (one "STRING")]
         [(BDELIM) (if (regexp-match? #rx"\\\\`" slice) 'escaped-backtick (one "DELIMITEDIDENTIFIER"))]
         [(BOOL DATE DATETIME TIME) (one (symbol->string (tok-type t)))]
         [(EXTERNAL)
          (define b (+ a (caar (regexp-match-positions #px"[^\\s]" slice 1))))
          (loop (cdr toks)
                (list* (list (case (string-ref text b) [(#\') "STRING"] [(#\`) "DELIMITEDIDENTIFIER"] [else (word-type (substring text b z))]) b z)
                       (list "%" a (add1 a))
                       acc))]
         [(type)
          (if (and (pair? (cdr toks)) (eq? (tok-type (cadr toks)) '+) (= (start-of (cadr toks)) z))
              (loop (cddr toks) (cons (list "type+" a (add1 z)) acc))
              (one "IDENTIFIER"))]
         [else (one (word-type slice))])])))

;; ---- 2. nesting: both trees in one form ---------------------------------------------------------------
;; A Shape is what both trees are turned into: lists headed by a word of this file, their leaves
;; the VALUES of the tokenizer's tokens (ANTLR's tree names a token by where it starts).
;;   (doc (map url name) (uses url alias mode) (imports url) (const name Expr) Group …)
;;   (group name ((param mode name type) …) extends type-mode Rule …)
;;   (rule (Source …) (Target …)|#f (then (Expr …) (Rule …)|#f)|#f name|#f)
;;   (source (name …) ((type n) (card low high) (default Expr) (mode m) (as n) (where Expr) (check Expr) (log Expr) …))
;;   (target (name …) ((value Expr) (as n) (mode m [shared]) …)) | (invoke Expr ((as n) …))
;;   Expr: (bin op Expr Expr) (type op Expr (name …)) (sign op Expr) (dot Expr name)
;;         (call-on Expr name Expr …) (index Expr Expr) (paren Expr) (name n) (call n Expr …)
;;         (special v) (extern n) (lit v) (quantity n unit) (empty)

;; ours-shape : Tree -> Shape
(define (ours-shape tree)
  (define (id x) (match x [(list 'identifier a) a]))
  (define (expr t)
    (match t
      [(list 'fp-expr e) (expr e)]
      [(list (or 'implies-expr 'or-expr 'and-expr 'membership-expr 'equality-expr 'inequality-expr
                 'union-expr 'additive-expr 'multiplicative-expr) first rest ...)
       (let loop ([acc (expr first)] [rest rest])
         (match rest ['() acc] [(list* op operand more) (loop (list 'bin op acc (expr operand)) more)]))]
      [(list 'type-expr first rest ...)
       (let loop ([acc (expr first)] [rest rest])
         (match rest ['() acc] [(list* op (cons 'type-spec names) more) (loop (list 'type op acc (map id names)) more)]))]
      [(list 'unary-expr e) (expr e)]
      [(list 'unary-expr (? string? op) e) (list 'sign op (expr e))]
      [(list 'postfix-expr first tails ...)
       (for/fold ([acc (expr first)]) ([tail (in-list tails)])
         (match tail
           [(list 'postfix-tail (list 'invocation (list 'member name))) (list 'dot acc (id name))]
           [(list 'postfix-tail (list 'invocation (list 'function-call name))) (list 'call-on acc (id name))]
           [(list 'postfix-tail (list 'invocation (list 'function-call name (cons 'arg-list args)))) (list* 'call-on acc (id name) (map expr args))]
           [(list 'postfix-tail (list 'invocation (list 'special-var v))) (list 'dot acc v)]
           [(list 'postfix-tail (list 'indexer e)) (list 'index acc (expr e))]))]
      [(list 'primary (and e (cons 'fp-expr _))) (list 'paren (expr e))]
      [(list 'primary e) (expr e)]
      [(list 'literal "{" "}") '(empty)]
      [(list 'literal (list 'quantity n)) (list 'lit n)]
      [(list 'literal (list 'quantity n (list 'unit u))) (list 'quantity n u)]
      [(list 'literal v) (list 'lit v)]
      [(list 'member name) (list 'name (id name))]
      [(list (or 'function-call 'gcall) name) (list 'call (id name))]
      [(list (or 'function-call 'gcall) name (cons 'arg-list args)) (list* 'call (id name) (map expr args))]
      [(list 'special-var v) (list 'special v)]
      [(list 'external-constant v) (list 'extern v)]))
  (define (part parts tag) (assq tag (filter pair? parts)))
  (define (source s)
    (match s
      [(list 'rule-source (cons 'rule-context names) parts ...)
       (list 'source (map id names)
             (for/list ([p (in-list parts)])
               (match p
                 [(list 'source-type n) (list 'type (id n))]
                 [(list 'source-cardinality low (list 'upper-bound high)) (list 'card low high)]
                 [(list 'source-default e) (list 'default (expr e))]
                 [(list 'source-list-mode m) (list 'mode m)]
                 [(list 'salias n) (list 'as (id n))]
                 [(list 'where-clause e) (list 'where (expr e))]
                 [(list 'check-clause e) (list 'check (expr e))]
                 [(list 'log-clause e) (list 'log (expr e))])))]))
  (define (target-part p)
    (match p
      [(list 'transform e) (list 'value (expr e))]
      [(list 'salias n) (list 'as (id n))]
      [(list 'target-list-mode m) (list 'mode m)]
      [(list 'target-list-mode m (list 'share-id shared)) (list 'mode m shared)]))
  (define (target t)
    (match t
      [(list 'rule-target (cons 'rule-context names) parts ...) (list 'target (map id names) (map target-part parts))]
      [(list 'rule-target (and call (cons 'function-call _)) parts ...) (list 'invoke (expr call) (map target-part parts))]))
  (define (rule r)
    (match r
      [(cons 'frule parts)
       (list 'rule
             (map source (cdr (part parts 'rule-sources)))
             (cond [(part parts 'rule-targets) => (lambda (ts) (map target (cdr ts)))] [else #f])
             (cond [(part parts 'dependent)
                    => (lambda (d)
                         (list 'then
                               (for/list ([p (in-list (cdr d))] #:when (eq? (car p) 'gcall)) (expr p))
                               (cond [(part (cdr d) 'rule-block) => (lambda (b) (map rule (cdr b)))] [else #f])))]
                   [else #f])
             (cond [(part parts 'rule-name) => cadr] [else #f]))]
      [(cons 'short-rule _) '(short-rule)]))
  (define (top p)
    (match p
      [(list 'metadata _) #f]                                  ; a comment, to HL7's lexer
      [(list 'map-decl (list 'url u) name) (list 'map u (if (pair? name) (id name) name))]
      [(list 'structure (list 'url u) parts ...)
       (list 'uses u (cond [(part parts 'structure-alias) => (lambda (a) (id (cadr a)))] [else #f]) (cadr (part parts 'model-mode)))]
      [(list 'imports (list 'url u)) (list 'imports u)]
      [(list 'const name e) (list 'const (id name) (expr e))]
      [(cons 'conceptmap _) '(conceptmap)]
      [(list 'fgroup name (cons 'parameters params) parts ...)
       (list* 'group (id name)
              (for/list ([p (in-list params)])
                (match p
                  [(list 'parameter (list 'input-mode m) n more ...)
                   (list 'param m (id n) (match more [(list (list 'param-type ty)) (id ty)] [_ #f]))]))
              (cond [(part parts 'extends-clause) => (lambda (e) (id (cadr e)))] [else #f])
              (cond [(part parts 'type-mode) => (lambda (m) (apply string-append (cdr m)))] [else #f])
              (for/list ([p (in-list parts)] #:when (memq (car p) '(frule short-rule))) (rule p)))]))
  (cons 'doc (filter values (map top (cdr tree)))))

;; official-shape : ANTLR's tree, (offset -> a token's value), (offset -> ANTLR's token's text) -> Shape
(define (official-shape tree leaf text-at)
  (define (subs t) (filter pair? (cdr t)))
  (define (sub t name) (assq name (subs t)))
  (define (expr t)
    (match t
      [(list 'fhirPath e) (expr e)]
      [(list 'termExpression term) (term-shape term)]
      [(list 'invocationExpression e (? number?) inv)
       (match inv
         [(list 'memberInvocation (list 'fpIdentifier o)) (list 'dot (expr e) (leaf o))]
         [(list 'functionInvocation f) (list* 'call-on (expr e) (function f))]
         [(list (or 'thisInvocation 'indexInvocation 'totalInvocation) o) (list 'dot (expr e) (leaf o))])]
      [(list 'indexerExpression e _ index _) (list 'index (expr e) (expr index))]
      [(list 'polarityExpression (? number? o) e) (list 'sign (leaf o) (expr e))]
      [(list (or 'multiplicativeExpression 'additiveExpression 'unionExpression 'inequalityExpression
                 'equalityExpression 'membershipExpression 'andExpression 'orExpression 'impliesExpression)
             left (? number? o) right)
       (list 'bin (leaf o) (expr left) (expr right))]
      [(list 'typeExpression e (? number? o) (list 'typeSpecifier (cons 'qualifiedIdentifier names)))
       (list 'type (leaf o) (expr e) (for/list ([n (in-list names)] #:when (pair? n)) (leaf (cadr n))))]))
  (define (function f)                                           ; -> (name Expr …)
    (match f
      [(list 'function (list 'fpIdentifier o) _ more ...)
       (cons (leaf o) (match more [(list (cons 'fpParamList args) _) (map expr (filter pair? args))] [_ '()]))]))
  (define (term-shape t)
    (match t
      [(list 'invocationTerm (list 'memberInvocation (list 'fpIdentifier o))) (list 'name (leaf o))]
      [(list 'invocationTerm (list 'functionInvocation f)) (cons 'call (function f))]
      [(list 'invocationTerm (list (or 'thisInvocation 'indexInvocation 'totalInvocation) o)) (list 'special (leaf o))]
      [(list 'literalTerm (list 'nullLiteral _ _)) '(empty)]
      [(list 'literalTerm (list 'quantityLiteral (list 'quantity n))) (list 'lit (leaf n))]
      [(list 'literalTerm (list 'quantityLiteral (list 'quantity n (list 'unit u)))) (list 'quantity (leaf n) (leaf (if (pair? u) (cadr u) u)))]
      [(list 'literalTerm (list _ (? number? o))) (list 'lit (leaf o))]
      [(list 'externalConstantTerm (list 'externalConstant o _)) (list 'extern (leaf o))]
      [(list 'parenthesizedTerm _ e _) (list 'paren (expr e))]))
  (define (names context) (for/list ([n (in-list (subs context))]) (leaf (cadr n))))      ; (ruleContext (identifier o) o …)
  (define (invocation i)                                         ; mapping.g4's: a name and literals or ids
    (match i
      [(list 'invocation (list 'identifier o) _ more ...)
       (list* 'call (leaf o)
              (match more
                [(list (cons 'paramList params) _)
                 (for/list ([p (in-list (filter pair? params))])
                   (match p
                     [(list 'param (list 'literal l)) (list 'lit (leaf l))]
                     [(list 'param (list 'id n)) (list 'name (leaf n))]))]
                [_ '()]))]))
  (define (alias a) (list 'as (leaf (cadr (caddr a)))))          ; (alias o (identifier o))
  (define (source s)
    (list 'source (names (cadr s))
          (for/list ([p (in-list (cddr s))])
            (match p
              [(list 'sourceType _ (list 'identifier o)) (list 'type (leaf o))]
              [(list 'sourceCardinality low _ (list 'upperBound high)) (list 'card (leaf low) (leaf high))]
              [(list 'sourceDefault _ _ e _) (list 'default (expr e))]
              [(list 'sourceListMode o) (list 'mode (leaf o))]
              [(cons 'alias _) (alias p)]
              [(list 'whereClause _ _ e _) (list 'where (list 'paren (expr e)))]
              [(list 'checkClause _ _ e _) (list 'check (list 'paren (expr e)))]
              [(list 'log _ _ e _) (list 'log (expr e))]))))
  (define (target t)
    (define (parts ps)
      (for/list ([p (in-list (filter pair? ps))])
        (match p
          [(list 'transform (list 'literal o)) (list 'value (list 'lit (leaf o)))]
          [(list 'transform (and context (cons 'ruleContext _)))
           (list 'value (let ([all (names context)])
                          (for/fold ([acc (list 'name (car all))]) ([n (in-list (cdr all))]) (list 'dot acc n))))]
          [(list 'transform (and i (cons 'invocation _))) (list 'value (invocation i))]
          [(cons 'alias _) (alias p)]
          [(list 'targetListMode o) (list 'mode (leaf o))])))
    (match (cadr t)
      [(cons 'ruleContext _) (list 'target (names (cadr t)) (parts (cddr t)))]
      [(cons 'invocation _) (list 'invoke (invocation (cadr t)) (parts (cddr t)))]))
  (define (rule r)
    (list 'rule
          (map source (subs (sub r 'ruleSources)))
          (cond [(sub r 'ruleTargets) => (lambda (ts) (map target (subs ts)))] [else #f])
          (cond [(sub r 'dependent)
                 => (lambda (d)
                      (list 'then
                            (for/list ([p (in-list (subs d))] #:when (eq? (car p) 'invocation)) (invocation p))
                            (cond [(sub d 'rules) => (lambda (b) (map rule (subs b)))] [else #f])))]
                [else #f])
          (cond [(sub r 'ruleName) => (lambda (n) (leaf (cadr (cadr n))))] [else #f])))
  (define (top p)
    (match p
      [(list 'mapId _ (list 'url u) _ (list 'identifier n)) (list 'map (leaf u) (leaf n))]
      [(list 'structure _ (list 'url u) more ...)
       (list 'uses (leaf u)
             (cond [(assq 'structureAlias (filter pair? more)) => (lambda (a) (leaf (cadr (caddr a))))] [else #f])
             (leaf (cadr (assq 'modelMode (filter pair? more)))))]
      [(list 'imports _ (list 'url u)) (list 'imports (leaf u))]
      [(list 'constant _ (list 'id n) _ e _) (list 'const (leaf n) (expr e))]
      [(cons 'group _)
       (list* 'group (leaf (cadr (sub p 'id)))
              (for/list ([q (in-list (subs (sub p 'parameters)))])
                (list 'param (leaf (cadr (sub q 'inputMode))) (leaf (cadr (sub q 'id)))
                      (cond [(sub q 'type) => (lambda (ty) (leaf (cadr (caddr ty))))] [else #f])))
              (cond [(sub p 'extendsClause) => (lambda (e) (leaf (cadr (caddr e))))] [else #f])
              (cond [(sub p 'typeMode) => (lambda (m) (text-at (cadr (caddr m))))] [else #f])
              (map rule (subs (sub p 'rules))))]))
  (cons 'doc (map top (subs tree))))

;; ---- 3. the forms read beyond mapping.g4 --------------------------------------------------------------
;; Each class is a form the package's documents name (CLAUDE.md "The specified language; the
;; printer", "Second corpus", "Quality, performance and specification pass", parser/grammar.rkt's
;; header and its `identifier` rule), with the sentence that names it.
(define classes
  '((no-map-line . "the header: the specification's text writes `/// url = …`, `/// name = …` metadata lines, the g4 `map url = name`; a text with no `map` line is read (CLAUDE.md: \"The header is `/// url = '…'` and `/// name = '…'` metadata lines in the text (SHALL) and `map url = name` in the g4 … BOTH forms are read\")")
    (metadata-value . "a `///` metadata line whose value is markdown over several lines (\"\"\"…\"\"\"): to HL7's lexer only its first line is a comment (CLAUDE.md: \"metadata lines (any element of the resource, `name.property` paths, `\"\"\"` markdown …)\")")
    (double-quoted . "a \"double-quoted\" url, rule name or string: the text's form, which HL7's lexer has no token for (CLAUDE.md: \"a url is \\\"double-quoted\\\" in the text and `backticked` in the g4; a rule's name \\\"double-quoted\\\" in the text and a bare id in the g4; the text writes strings in either quote\")")
    (conceptmap . "an embedded `conceptmap` block (the g4: \"Syntax for embedded ConceptMaps excluded for now\"; `specification-notes` says so of each)")
    (keyword-as-name . "a keyword as a name: an element, a variable, a group or a type named `source`, `first`, `contains`, `day` … (grammar.rkt: \"keyword tokens usable as plain identifiers inside expressions and FML contexts\"; the g4's `identifier` takes none, and with FHIRPath's rules in it FHIRPath's words are keywords of the whole map)")
    (name-not-an-id . "a name with an underscore or in backticks where the g4 writes `id` (a group, a parameter, a constant, a rule, an argument): the g4's `id` is letters and digits, its `identifier` takes both; one kind of name is read here (grammar.rkt's header)")
    (rule-name-in-single-quotes . "a rule's name in single quotes (`specification-notes`: \"the specification writes a rule's name in double quotes\")")
    (share-names-a-rule . "`share` and a name after it, then the rule's own name: `share <id>` is the StructureMap's listRuleId (`specification-notes`: \"the specified language has no syntax for the rule that shares\")")
    (where-before-alias . "`where` before the alias (the R3/R4 inter-version maps write `where … as v`; `specification-notes`)")
    (condition-without-parentheses . "`where x` / `check x` without parentheses (`specification-notes`: \"the specification writes the expression in parentheses\")")
    (transform-in-parentheses . "a transform that is an expression in parentheses, `= (a & b)`: the specification's text (its short hand for `evaluate`), not the g4's `literal | ruleContext | invocation`")
    (transform-expression . "a transform that is a FHIRPath expression or a FHIRPath literal the g4's `literal` has not (a quantity, `{ }`, a %constant) without parentheses (`specification-notes`: \"the specification writes an expression in parentheses\"; grammar.rkt: \"literal | copy-context | invocation — all FHIRPath primaries\")")
    (argument-expression . "an expression given to a transform or a group, `evaluate(v, a.b)`, `then g(a.b)`: the g4's parameter is a literal or an id (`specification-notes` for a group: \"a group is given variables and literals\"; the text's `evaluate`, `append` take expressions)")
    (short-form . "the short form `src -> tgt: a, b;` (CLAUDE.md: \"the metadata lines and the short form … are in the text alone\")")
    (type-plus-apart . "`<<type +>>` with a space: the tokenizer makes `type` and `+` two tokens, so that `(type+1)` is an addition (parser/lexer.rkt; HL7's lexer has the one token `type+`)")
    (one-parameter . "a group of one parameter (CLAUDE.md: \"The formal grammar wants two parameters to a group; one is read (the StructureMap allows it) and not remarked on\")")
    (declarations-in-any-order . "`uses`, `imports`, `let` in any order (the g4: every `uses`, then every `imports`, then every `let`; grammar.rkt's `fml-doc`; CLAUDE.md: \"`conceptmap` anywhere among the declarations\")")
    (no-group . "a map with no group (CLAUDE.md: \"a map with no groups (a conceptmap library)\"; the g4: `group+`)")))

;; a text of each form: the parser reads it, ANTLR refuses it (the test checks: where the form stands)
(define (in-official-map . rules)
  (string-append "map `http://x` = m\ngroup g(source s, target t) {\n" (apply string-append rules) "\n}\n"))
(define class-examples
  (list (cons 'no-map-line "/// url = 'http://x'\n/// name = 'm'\ngroup g(source s, target t) { s.a -> t.a; }")
        (cons 'metadata-value "map `http://x` = m\n/// description = \"\"\"\nwords\nmore words\n\"\"\"\ngroup g(source s, target t) { s.a -> t.a; }")
        (cons 'double-quoted (in-official-map "s.a as a -> t.a = a \"copy a\";"))
        (cons 'conceptmap "map `http://x` = m\nconceptmap 'cm' { prefix s = 'http://s' prefix t = 'http://t' s:a == t:b }\ngroup g(source s, target t) { s.a -> t.a; }")
        (cons 'keyword-as-name (in-official-map "s.source as v -> t.first = v;"))
        (cons 'keyword-as-name (in-official-map "s.a as a where (a.day > 1) -> t.a = a;"))
        (cons 'name-not-an-id "map `http://x` = m\ngroup copy_all(source s, target t) { s.a -> t.a; }")
        (cons 'rule-name-in-single-quotes (in-official-map "s.a as a -> t.a = a 'copy a';"))
        (cons 'share-names-a-rule (in-official-map "s.a as a -> t.a as b share shared copies;"))
        (cons 'where-before-alias (in-official-map "s.a where (b = 1) as a -> t.a = a;"))
        (cons 'condition-without-parentheses (in-official-map "s.a as a where a.b = 1 -> t.a = a;"))
        (cons 'condition-without-parentheses (in-official-map "s.a as a check (a.b = 1) or (a.c = 2) -> t.a = a;"))
        (cons 'transform-in-parentheses (in-official-map "s.a as a -> t.a = (a.b & 'x');"))
        (cons 'transform-expression (in-official-map "s.a as a -> t.a = a.b.exists();"))
        (cons 'transform-expression (in-official-map "s.a as a -> t.a = 5 days;"))
        (cons 'argument-expression (in-official-map "s.a as a -> t.a = evaluate(a, a.b.first());"))
        (cons 'argument-expression (in-official-map "s.a as a then g(a.b, t);"))
        (cons 'short-form (in-official-map "s -> t: a, b;"))
        (cons 'type-plus-apart "map `http://x` = m\ngroup g(source s, target t) <<type +>> { s.a -> t.a; }")
        (cons 'one-parameter "map `http://x` = m\ngroup g(source s) { s.a as a then h(a, a); }")
        (cons 'declarations-in-any-order "map `http://x` = m\nimports `http://i`\nuses `http://s` as source\ngroup g(source s, target t) { s.a -> t.a; }")
        (cons 'no-group "map `http://x` = m\nuses `http://s` as source\n")))

;; respelled : string -> string | #f   a map as mapping.g4 spells what the specification's text
;; spells otherwise, so that ANTLR goes on to what else is in it: a `map` line where there is
;; none, a "double-quoted" url in backticks, a "double-quoted" rule name a bare id (left out when
;; it is no id), any other "double-quoted" text in single quotes. #f for a map that does not parse.
(define (respelled text)
  (define toks (text-tokens text))
  (define answer (and toks (descend toks)))
  (cond
    [(and answer (pair? answer))
     (define rule-names                                          ; the offsets of the rule names
       (for/list ([(tree place) (in-hash (cdr answer))] #:when (eq? (car tree) 'rule-name)) (caddr place)))
     (define out (open-output-string))
     (unless (assq 'map-decl (filter pair? (cdr (car answer)))) (write-string "map `http://example.org/respelled` = respelled\n" out))
     (define (plain-id? value)                                   ; a word HL7's lexer makes an IDENTIFIER of, with no underscore
       (and (regexp-match? #px"^[A-Za-z][A-Za-z0-9]*$" value) (not (member value official-words))))
     (define (in-backticks value) (string-append "`" (regexp-replace* #rx"[`\\\\]" value "") "`"))
     (define map-name                                            ; the offset of the name in `map url = name`
       (let ([others (filter (lambda (t) (not (eq? (tok-type t) 'METADATA))) toks)])
         (and (>= (length others) 4) (eq? (tok-type (car others)) 'map) (tok-offset (cadddr others)))))
     (for/fold ([at 0] [before #f] #:result (write-string (substring text at) out))
               ([t (in-list toks)])
       (write-string (substring text at (start-of t)) out)
       (define value (tok-val t))
       (write-string
        (cond
          [(not (eq? (tok-type t) 'DELIM)) (substring text (start-of t) (end-of t))]
          [(memq before '(map uses imports)) (in-backticks value)]
          [(memv (tok-offset t) rule-names) (if (plain-id? value) (string-append " " value " ") "")]
          [(eqv? (tok-offset t) map-name) (if (plain-id? value) value (in-backticks value))]
          [else (string-append "'" (regexp-replace* #rx"['\\\\]" value "") "'")])
        out)
       (values (end-of t) (tok-type t)))
     (get-output-string out)]
    [else #f]))

;; in-parentheses? : fp-expr datum -> boolean   the whole expression is one `( … )` (parse.rkt's)
(define (in-parentheses? d)
  (match d
    [(list 'primary (cons 'fp-expr _)) #t]
    [(list (? symbol?) (? pair? only)) (in-parentheses? only)]
    [_ #f]))
;; down : datum -> datum   down the one-part nodes of an expression, to what it is
(define (down d)
  (match d
    [(list (or 'fp-expr 'implies-expr 'or-expr 'and-expr 'membership-expr 'equality-expr 'inequality-expr
               'union-expr 'type-expr 'additive-expr 'multiplicative-expr 'unary-expr 'primary) (? pair? only))
     (down only)]
    [(list 'postfix-expr (? pair? only)) (down only)]
    [_ d]))
;; official-literal? : datum -> boolean   one of mapping.g4's literals (a number with no unit, a
;; 'string', a date, a time, a boolean)
(define (official-literal? d)
  (match (down d)
    [(list 'literal (list 'quantity _)) #t]
    [(list 'literal (? (lambda (v) (not (pair? v))) v)) #t]
    [_ #f]))
(define (official-argument? d) (or (official-literal? d) (match (down d) [(list 'member _) #t] [_ #f])))
;; official-transform? : fp-expr datum -> boolean   mapping.g4's `literal | ruleContext | invocation`
(define (official-transform? d)
  (or (official-literal? d)
      (match (down d)
        [(list 'member _) #t]
        [(list 'function-call _) #t]
        [(list 'function-call _ (cons 'arg-list args)) (andmap official-argument? args)]
        [(list 'postfix-expr (list 'primary (list 'member _)) (list 'postfix-tail (list 'invocation (list 'member _))) ...) #t]
        [_ #f])))

;; class-at : string Ours place -> symbol | #f   the form that stands, in the parser's reading of
;; the text, where ANTLR refuses it
(define (class-at text o p)
  (define toks (ours-tokens o))
  (define tree (car (ours-answer o)))
  (define k (and (number? p) (for/first ([t (in-list toks)] [k (in-naturals)] #:when (and (<= (start-of t) p) (< p (end-of t)))) k)))
  (define tok (and k (list-ref toks k)))
  (define type (and tok (tok-type tok)))
  ;; the rules that hold the place, outermost first, each (cons name syntax), in brag's tree
  (define path
    (if (number? p)
        (let loop ([s (brag-syntax toks)] [acc '()])
          (define parts (syntax->list s))
          (cond [(and parts (pair? parts) (symbol? (syntax-e (car parts))))
                 (define q (add1 p))
                 (define inner
                   (for/first ([c (in-list (cdr parts))]
                               #:when (and (syntax-position c) (<= (syntax-position c) q) (< q (+ (syntax-position c) (syntax-span c)))))
                     c))
                 (if inner (loop inner (cons (cons (syntax-e (car parts)) s) acc)) (reverse (cons (cons (syntax-e (car parts)) s) acc)))]
                [else (reverse acc)]))
        '()))
  (define names (map car path))
  (define (node name) (cond [(assq name (reverse path)) => (lambda (n) (syntax->datum (cdr n)))] [else #f]))
  (define innermost (and (pair? names) (last names)))
  (define parent (and (pair? names) (pair? (cdr names)) (cadr (reverse names))))
  (define slice (and tok (substring text (start-of tok) (end-of tok))))
  (define (keyword-token? t) (not (memq (tok-type t) '(IDENTIFIER BDELIM))))
  (define official-fhirpath?                      ; an expression where mapping.g4 has `fhirPath`
    (and (memq 'fp-expr names) (ormap (lambda (n) (memq n names)) '(where-clause check-clause log-clause source-default const)) #t))
  (cond
    [(not (assq 'map-decl (filter pair? (cdr tree)))) 'no-map-line]
    [(eq? type 'METADATA) 'metadata-value]
    [(eq? type 'DELIM) 'double-quoted]
    [(memq 'conceptmap names) 'conceptmap]
    ;; a name that is a keyword to HL7's lexer (FHIRPath takes `as`, `contains`, `in`, `is` as names)
    [(and (eq? innermost 'identifier)
          (keyword-token? tok)
          (not (and official-fhirpath? (member slice '("as" "contains" "in" "is")))))
     'keyword-as-name]
    [(and (memq 'type-mode names) (eq? type 'type)) 'type-plus-apart]
    [(and (eq? innermost 'rule-name) (eq? type 'STRING)) 'rule-name-in-single-quotes]
    [(and (eq? innermost 'rule-name) (>= k 2) (eq? (tok-type (list-ref toks (- k 2))) 'share)
          (match (node 'frule) [(list 'frule _ (list 'rule-targets _ ... (list 'rule-target _ ... (list 'target-list-mode "share" (list 'share-id _)))) _ ...) #t] [_ #f]))
     'share-names-a-rule]
    [(and (or (eq? type 'BDELIM) (and (eq? type 'IDENTIFIER) (regexp-match? #rx"_" slice)))
          (or (and (eq? innermost 'identifier) (memq parent '(fgroup parameter const extends-clause)))
              (eq? innermost 'rule-name)
              (and (memq 'arg-list names) (not official-fhirpath?))))
     'name-not-an-id]
    [(and (eq? type 'as) (eq? innermost 'salias) (eq? parent 'rule-source)
          (match (node 'rule-source) [(list 'rule-source _ ... (cons 'where-clause _) (cons 'salias _) _ ...) #t] [_ #f]))
     'where-before-alias]
    [(and (node 'where-clause) (not (in-parentheses? (cadr (node 'where-clause))))) 'condition-without-parentheses]
    [(and (node 'check-clause) (not (in-parentheses? (cadr (node 'check-clause))))) 'condition-without-parentheses]
    [(and (not official-fhirpath?) (memq 'arg-list names)
          ;; the call is a group's, a target's, or the whole of a transform
          (or (not (node 'transform)) (match (down (cadr (node 'transform))) [(cons 'function-call _) #t] [_ #f]))
          (for/or ([n (in-list (reverse path))] #:when (memq (car n) '(gcall function-call)))
            (match (syntax->datum (cdr n))
              [(list _ _ (cons 'arg-list args)) (not (andmap official-argument? args))]
              [_ #f])))
     'argument-expression]
    [(and (node 'transform) (not (official-transform? (cadr (node 'transform)))))
     (if (in-parentheses? (cadr (node 'transform))) 'transform-in-parentheses 'transform-expression)]
    [(memq 'short-rule names) 'short-form]
    [(and (eq? type '|)|) (eq? innermost 'parameters) (= (length (cdr (node 'parameters))) 1)) 'one-parameter]
    [(and (memq type '(uses imports let)) (= (length names) 2)) 'declarations-in-any-order]
    [(and (eq? p 'end) (not (assq 'fgroup (filter pair? (cdr tree))))) 'no-group]
    [else #f]))

;; ---- the texts ----------------------------------------------------------------------------------------
;; (listof (cons group-name (listof string)))
(define (groups)
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 20261207))
  (define generated (for/list ([k (in-range 900)]) (generated-map r)))
  (define derived (for/list ([k (in-range 1500)]) (derived-map r)))
  (define (mutants texts)
    (for*/list ([text (in-list texts)] [toks (in-value (text-tokens text))] #:when toks) (broken-text text toks r)))
  (define (sequences)
    (append*
     (for/list ([b (in-list official-beginnings)])
       (let each ([sequence (cdr b)] [left 2])
         (define answer (descend (kind-tokens sequence)))
         (cons (kinds-text sequence)
               (if (and (> left 0) (or (pair? answer) (= (refused-at answer) (length sequence))))
                   (append* (for/list ([k (in-list kinds)]) (each (append sequence (list k)) (sub1 left))))
                   '()))))))
  (define respelt (filter values (map respelled (append corpus-texts (map cdr (interversion-texts))))))
  (list (cons "the corpus maps" corpus-texts)
        (cons "the corpus and the inter-version maps, the header and the quotes respelled as mapping.g4 has them" respelt)
        (cons "a text of each form read beyond mapping.g4" (map cdr class-examples))
        (cons "the guide's maps" guide-texts)
        (cons "the corpus maps as printed" (printed-texts))
        (cons "the inter-version maps" (map cdr (interversion-texts)))
        (cons "maps generated over this package's grammar" generated)
        (cons "maps derived from HL7's grammars" derived)
        (cons "corpus maps with one token changed" (append* (for/list ([k (in-range 10)]) (mutants corpus-texts))))
        (cons "derived maps with one token changed" (mutants derived))
        (cons "generated maps with one token changed" (mutants (take generated 300)))
        (cons "every short sequence of tokens after a beginning HL7's grammar has" (sequences))
        (cons "what follows a type test, in a condition and in a constant"
              (map kinds-text
                   (append (maps-completed (append official-group-open (kinds-of 'IDENTIFIER 'where '|(| 'IDENTIFIER 'is 'IDENTIFIER)) type-test-kinds 4 (kinds-of '|)| '|;| '|}|))
                           (maps-completed (append official-map-line (kinds-of 'let 'IDENTIFIER '= 'IDENTIFIER 'as 'IDENTIFIER)) type-test-kinds 3
                                           (append (kinds-of '|;|) (list-tail official-group-open (length official-map-line)) (kinds-of '|}|))))))
        (cons "soups of characters" (for/list ([k (in-range 3000)]) (character-soup r)))))

;; shown : string -> string   a text, cut short, on one line
(define (shown text) (let ([t (regexp-replace* #rx"\n" text "\\\\n")]) (if (> (string-length t) 160) (string-append (substring t 0 160) "…") t)))
;; around : string place -> string   the text about a place
(define (around text p)
  (cond [(eq? p 'end) (format "at its end: …~a" (shown (substring text (max 0 (- (string-length text) 60)))))]
        [else (format "at ~a: …~a⟦~a" p (shown (substring text (max 0 (- p 40)) p)) (shown (substring text p (min (string-length text) (+ p 40)))))]))

(cond
  [(not (and jar (file-exists? jar) java javac))
   (printf "  ANTLR: not asked (set FML_ANTLR to antlr-4.13.2-complete.jar, with java and javac on the PATH)\n")]
  [else
   (define all (groups))
   (define texts (append* (map cdr all)))
   (define answers (ask texts))
   (test-case "ANTLR answered for every text"
     (check-equal? (length answers) (length texts)))
   (define oursides (map ours-of texts))

   (define problems '())                                         ; (list what text detail), newest first
   (define (problem! what text detail) (set! problems (cons (list what text detail) problems)))

   ;; ---- 5. tokens ----
   (define token-counts (make-hasheq))                           ; what was compared, and what could not be
   (for ([text (in-list texts)] [a (in-list answers)] [o (in-list oursides)])
     (define expected (as-official (ours-tokens o) text))            ; of the tokens before text that is none
     (define (count! what) (hash-update! token-counts what add1 0))
     (cond
       [(symbol? expected) (count! expected)]
       ;; a `%` with no name after it is no token here (an external constant is one token); to
       ;; HL7's lexer it is one, which its parser then refuses
       [(and (ours-lex-error o) (char=? (string-ref text (ours-lex-error o)) #\%)) (count! 'percent-alone)]
       [(ours-lex-error o)
        (count! 'no-token)
        (unless (equal? (asked-lex-error a) (ours-lex-error o))
          (count! 'no-token-elsewhere)
          (problem! "text that is no token to the tokenizer: ANTLR's lexer stops elsewhere" text
                    (format "the tokenizer stops ~a; ANTLR's lexer ~a" (around text (ours-lex-error o))
                            (if (asked-lex-error a) (around text (asked-lex-error a)) "nowhere"))))]
       [else
        (count! 'compared)
        (unless (and (not (asked-lex-error a)) (equal? expected (asked-tokens a)))
          (count! 'cut-otherwise)
          (problem! "ANTLR's lexer cuts a text otherwise than the tokenizer" text
                    (cond [(asked-lex-error a) (format "ANTLR's lexer takes no token ~a" (around text (asked-lex-error a)))]
                          [else (for/first ([e (in-list (append expected '(#f)))] [g (in-list (append (asked-tokens a) '(#f)))] #:unless (equal? e g))
                                  (format "the tokenizer's ~a, ANTLR's ~a" e g))])))]))
   (define (tokens-of-kind what) (hash-ref token-counts what 0))
   (printf "  tokens: of ~a texts, ~a hold only tokens HL7's lexer has, and ANTLR's lexer makes the same of ~a; ~a hold text that is no token, at the same place for ANTLR's lexer in ~a; not compared: ~a with a \"double-quoted\" text, ~a with a `///` metadata line, ~a with a backslash before a backtick in a `delimited identifier`, ~a with a `%` and no name after it\n"
           (length texts) (tokens-of-kind 'compared) (- (tokens-of-kind 'compared) (tokens-of-kind 'cut-otherwise))
           (tokens-of-kind 'no-token) (- (tokens-of-kind 'no-token) (tokens-of-kind 'no-token-elsewhere))
           (tokens-of-kind 'double-quoted) (tokens-of-kind 'metadata) (tokens-of-kind 'escaped-backtick) (tokens-of-kind 'percent-alone))

   ;; ---- 1 to 4 ----
   (define tallies (make-hash))                                  ; (list group what) -> count
   (define (count! group what) (hash-update! tallies (list group what) add1 0))
   (define class-counts (make-hasheq))
   (define later-counts (make-hasheq))
   (let loop ([all all] [answers answers] [oursides oursides])
     (unless (null? all)
       (define name (car (car all)))
       (define n (length (cdr (car all))))
       (for ([text (in-list (cdr (car all)))] [a (in-list (take answers n))] [o (in-list (take oursides n))])
         (define theirs (asked-stops a))
         (define mine (ours-stops o))
         (cond
           ;; both read: the same nesting
           [(and (not theirs) (not mine))
            (define by-offset (for/hash ([t (in-list (ours-tokens o))]) (values (start-of t) (tok-val t))))
            (define their-texts (for/hash ([t (in-list (asked-tokens a))]) (values (cadr t) (substring text (cadr t) (caddr t)))))
            (define official
              (with-handlers ([exn:fail? (lambda (e) (list 'unreadable (exn-message e)))])
                (official-shape (asked-tree a) (lambda (offset) (hash-ref by-offset offset (lambda () (list 'no-token-at offset)))) (lambda (offset) (hash-ref their-texts offset #f)))))
            (define here (ours-shape (car (ours-answer o))))
            (cond [(equal? official here) (count! name 'same-nesting)]
                  [(regexp-match? #rx"share-id" (format "~s" (car (ours-answer o)))) (count! name 'share-names-a-rule)]
                  [else (count! name 'other-nesting)
                        (problem! "both read the text and nest it differently" text
                                  (let find ([x official] [y here])
                                    (cond [(and (pair? x) (pair? y) (= (length x) (length y)))
                                           (or (for/or ([p (in-list x)] [q (in-list y)]) (and (not (equal? p q)) (find p q))) "")]
                                          [else (format "ANTLR ~s, the parser ~s" x y)])))])]
           ;; ANTLR reads, the parser refuses: a sentence of HL7's grammars that is not read
           [(not theirs)
            (count! name 'not-read)
            (problem! "ANTLR reads the text and the parser refuses it" text (around text mine))]
           ;; the parser reads, ANTLR refuses: which form
           [(not mine)
            (define class (class-at text o theirs))
            (count! name 'read-beyond)
            (cond [class (hash-update! class-counts class add1 0)]
                  [else (problem! "the parser reads a text ANTLR refuses, in no form the documents name" text (string-append "ANTLR refuses it " (around text theirs)))])]
           ;; both refuse
           [(equal? theirs mine) (count! name 'refused-at-one-place)]
           [(place<? theirs mine)
            (count! name 'refused-later)
            (when (and (getenv "FML_ANTLR_LATER") (regexp-match? (regexp (getenv "FML_ANTLR_LATER")) name))
              (problem! (format "(asked for) both refuse, the parser further on: ~a" name) text (format "the parser ~a; ANTLR ~a" (around text mine) (around text theirs))))
            (define tok (and (number? theirs) (for/first ([t (in-list (ours-tokens o))] #:when (and (<= (start-of t) theirs) (< theirs (end-of t)))) t)))
            (hash-update! later-counts (if tok (tok-type tok) 'end) add1 0)]
           [else
            (count! name 'refused-earlier)
            (problem! "the parser refuses a text before ANTLR does" text (format "the parser ~a; ANTLR ~a" (around text mine) (around text theirs)))]))
       (loop (cdr all) (drop answers n) (drop oursides n))))

   (define (total what) (for/sum ([(k v) (in-hash tallies)] #:when (eq? (cadr k) what)) v))
   (for ([g (in-list all)])
     (define (of what) (hash-ref tallies (list (car g) what) 0))
     (printf "  ~a (~a): both read ~a (~a nested otherwise: `share` and a name); the parser reads and ANTLR refuses ~a; both refuse ~a at one place, ~a the parser further on; ANTLR reads and the parser refuses ~a; the parser refuses before ANTLR ~a\n"
             (car g) (length (cdr g)) (+ (of 'same-nesting) (of 'share-names-a-rule) (of 'other-nesting)) (of 'share-names-a-rule)
             (of 'read-beyond) (of 'refused-at-one-place) (of 'refused-later) (of 'not-read) (of 'refused-earlier)))
   (printf "  both read and nest otherwise, by decision — `share` and the name after it the rule shared with, where mapping.g4 has the rule's own name: ~a\n" (total 'share-names-a-rule))
   (printf "  the forms read beyond mapping.g4, by where ANTLR refuses a text the parser reads (~a texts):\n" (total 'read-beyond))
   (for ([c (in-list classes)])
     (printf "    ~a ~a\n" (hash-ref class-counts (car c) 0) (car c)))
   (printf "  both refuse and the parser goes on further than ANTLR: ~a, ANTLR stopping at a token of kind — ~a\n"
           (total 'refused-later)
           (string-join (for/list ([p (in-list (sort (hash->list later-counts) > #:key cdr))]) (format "~a ~a" (car p) (cdr p))) ", "))
   (define shown-of-each (let ([n (getenv "FML_ANTLR_SHOW")]) (or (and n (string->number n)) 5)))
   (for ([what (in-list (remove-duplicates (map car (reverse problems))))])
     (define these (filter (lambda (p) (equal? (car p) what)) (reverse problems)))
     (printf "  PROBLEM (~a texts): ~a\n" (length these) what)
     (for ([p (in-list these)] [k (in-range shown-of-each)])
       (printf "    ~a\n      ~a\n" (shown (cadr p)) (caddr p))))

   (test-case "3a. each form read beyond mapping.g4: a text of it is read by the parser, refused by ANTLR, and told as that form"
     (define from (for/sum ([g (in-list all)] #:break (equal? (car g) "a text of each form read beyond mapping.g4")) (length (cdr g))))
     (for ([example (in-list class-examples)] [k (in-naturals from)])
       (define a (list-ref answers k))
       (define o (list-ref oursides k))
       (check-false (ours-stops o) (cdr example))
       (cond [(eq? (car example) 'share-names-a-rule)
              (check-true (regexp-match? #rx"share-id" (format "~s" (car (ours-answer o)))))]
             [else
              (check-true (and (asked-stops a) #t) (cdr example))
              (check-equal? (and (asked-stops a) (class-at (cdr example) o (asked-stops a))) (car example) (cdr example))])))
   (test-case "1. every text ANTLR reads, the parser reads"
     (check-equal? (total 'not-read) 0))
   (test-case "2. a text both read is nested the same way (but `share` and a name)"
     (check-equal? (total 'other-nesting) 0)
     (check-true (> (total 'same-nesting) 1000)))
   (test-case "3. a text the parser reads and ANTLR refuses is in a form the documents name"
     (check-equal? (for/sum ([(k v) (in-hash class-counts)]) v) (total 'read-beyond))
     (for ([(k v) (in-hash class-counts)]) (check-true (and (assq k classes) #t))))
   (test-case "4. the parser never refuses a text before ANTLR does"
     (check-equal? (total 'refused-earlier) 0)
     (check-true (> (total 'refused-at-one-place) 1000)))
   (test-case "5. where the tokenizer makes only tokens HL7's lexer has, ANTLR's lexer makes the same"
     (check-equal? (tokens-of-kind 'cut-otherwise) 0)
     (check-equal? (tokens-of-kind 'no-token-elsewhere) 0)
     (check-true (> (tokens-of-kind 'compared) 30000))
     (check-true (> (tokens-of-kind 'no-token) 1000)))])
