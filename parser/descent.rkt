#lang racket/base

;;; descent.rkt — THE PARSER of the FHIR Mapping Language: tokens -> a tree, by recursive descent,
;;; written by hand.
;;;
;;; The grammar it reads is published as HL7 publishes it (mapping.g4, vendored) and as a brag
;;; grammar ported from that with FHIRPath's cascade inlined (grammar.rkt). Neither is what runs:
;;; this module is. brag's parser is general (it reads any context-free grammar) and cost 5 ms a
;;; corpus map — nearly all of what reading one took — and 80 ms of a process's first map; the
;;; mapping language is decided by the next token or two, so it is read here directly, a function
;;; to a rule, each headed by the rule as grammar.rkt writes it.
;;;
;;; The published grammar is held to this parser (tests/descent-test.rkt): for every text of the
;;; corpora, of the generated maps and of every short sequence of tokens, the parser brag builds
;;; from grammar.rkt gives the tree this one gives, with the same places, or refuses at the token
;;; this one refuses at. The token refused is the first that no map could hold where it stands.
;;;
;;; Data definitions.
;;; A Token is a `tok` (token.rkt; the tokenizer, lexer.rkt, makes them): its type a symbol — a
;;;   named kind (IDENTIFIER CALENDAR NUMBER STRING DELIM BDELIM BOOL DATE DATETIME TIME EXTERNAL
;;;   METADATA) or the text of a keyword or a mark (`where`, `->`, `;`) — its value, and where it
;;;   stood (line, column, offset, span).
;;; A Tree is brag's datum for the grammar: (rule-name part …), each part a Tree or a token's
;;;   value. A token the grammar cuts (`/`) is not in it, and what a bracket or a repetition
;;;   groups, or a rule the grammar splices (`@`), is spliced in. It is what parse.rkt lowers.
;;; A Place is (list line column position span): where a Tree stood, from its first token to its
;;;   last, cut ones included (column 0-based, position 1-based — a syntax object's).
;;; A Places is (hasheq Tree -> Place), for the rules parse.rkt asks the place of (`placed`).
;;; A Refused is (refused at): the index of the token that cannot stand where it does; the number
;;;   of tokens when the map ends where more is needed.
;;;
;;; One token chooses, nearly everywhere; where it takes more (a function's `(` after its name,
;;; the `:` of a concept map's mapping, the `:` after the target that makes a rule the short form)
;;; the parser looks ahead and then reads on. It never goes back: it takes a token or refuses
;;; it, and the token it refuses is the first that no map could hold there.
;;;
;;; Two forms the grammar reads two ways, and the one reading taken (what ANTLR's parser of the
;;; official grammars does with an optional part: it is taken when it can be):
;;;   a NUMBER and the calendar word or 'string' after it are a quantity with its unit
;;;     (`= 5 days;`, `= 5 'kg';`), not the number and the rule's name (any other name after a
;;;     number is the rule's name: `= 5 kg;`, as fhirpath.g4's `unit` reads it);
;;;   `share` and the name after it are the list mode with the rule it shares with (`share x;`),
;;;     not `share` and the rule's name.
;;; brag's parser answers the same for every such text of the test.

(require racket/contract
         "token.rkt")

(provide (struct-out refused)
         nested-type-expr
         (contract-out
          ;; descend : (listof Token) -> (cons Tree Places) | Refused
          [descend (-> (listof tok?) (or/c (cons/c pair? hash?) refused?))]
          ;; the rules whose place is kept
          [placed (listof symbol?)]))

(struct refused (at) #:transparent)

;; nested-type-expr : (listof part) -> Tree   the tree of `additive-expr (type-op type-spec
;; type-postfix? type-product* type-sum*)*` from its parts in order, nested as fhirpath.g4 nests it: the type
;; tests one `type-expr` for as long as nothing stands between two, and what follows a test a node
;; of the rule it continues — `postfix-expr`, `multiplicative-expr`, `additive-expr` — whose first
;; part is the test so far. (The parser's own trees and, in the tests, the published grammar's go
;; through it.)
(define (nested-type-expr parts)
  (let loop ([test (list (car parts))]                           ; the type-expr being written, newest first
             [rest (cdr parts)])
    (define (tested) (cons 'type-expr (reverse test)))
    (cond
      [(null? rest) (tested)]
      [(string? (car rest)) (loop (list* (cadr rest) (car rest) test) (cddr rest))]
      [else
       (define after (cdr (car rest)))                           ; (type-postfix first tail …) | (type-product op operand) | (type-sum op operand)
       (define continued
         (cond [(eq? (car (car rest)) 'type-postfix)
                `(postfix-expr ,(tested)
                               (postfix-tail ,(if (eq? (car (car after)) 'fp-expr) (list 'indexer (car after)) (list 'invocation (car after))))
                               ,@(cdr after))]
               [(eq? (car (car rest)) 'type-product) (list 'multiplicative-expr (tested) (car after) (cadr after))]
               [else (list 'additive-expr (tested) (car after) (cadr after))]))
       (loop (list continued) (cdr rest))])))

;; the rules whose Trees remember where they stood: what a check, a note of the specification or
;; an error of a run points at
(define placed '(fgroup frule rule-source rule-target where-clause check-clause target-list-mode
                 conceptmap metadata transform gcall rule-name structure))

;; ---- the kinds of token the rules choose by ------------------------------------------------------
;; identifier : IDENTIFIER | BDELIM | the keywords that are also names
(define identifier-kinds
  '(IDENTIFIER CALENDAR BDELIM as is in contains where check log first last single share default div mod
    source target map uses alias let group extends conceptmap prefix types type queried produced
    unmapped for not_first not_last only_one))
(define unit-kinds '(CALENDAR STRING))
(define literal-kinds '(STRING DELIM BOOL DATE DATETIME TIME))
(define special-kinds '($this $index $total))
(define rule-name-kinds '(DELIM STRING IDENTIFIER CALENDAR type conceptmap prefix unmapped for))
(define source-list-modes '(first not_first last not_last only_one))
(define target-list-modes '(first last single share))
(define model-modes '(source queried target produced))
(define concept-operators '(= != <= >= - ~ < >))

;; the operators of the FHIRPath cascade, lowest precedence first
(define implies-ops '(implies))
(define or-ops '(or xor))
(define and-ops '(and))
(define membership-ops '(in contains))
(define equality-ops '(= != ~ !~))
(define inequality-ops '(<= >= < >))
(define union-ops '(\|))
(define additive-ops '(+ - &))
(define multiplicative-ops '(* / div mod))
(define polarity-ops '(+ -))

;; descend : (listof Token) -> (cons Tree Places) | Refused
(define (descend tokens)
  (define toks (list->vector tokens))
  (define n (vector-length toks))
  (define places (make-hasheq))
  (let/ec stop
    ;; ---- the reader's state: the index of the next token ------------------------------------------
    (define i 0)
    ;; peek : [how-far] -> a token's kind | #f past the end
    (define (peek [ahead 0])
      (define k (+ i ahead))
      (and (< k n) (tok-type (vector-ref toks k))))
    ;; at? : (listof kind) -> boolean   the next token is of one of these kinds
    (define (at? kinds) (and (memq (peek) kinds) #t))
    ;; refuse : -> does not return   the next token cannot stand here (or the map ends here)
    (define (refuse) (stop (refused i)))
    ;; take : kind … -> a token's value   the next token, which must be of one of these kinds
    (define (take . kinds) (take-of kinds))
    (define (take-of kinds)
      (cond [(memq (peek) kinds) (begin0 (tok-val (vector-ref toks i)) (set! i (add1 i)))]
            [else (refuse)]))
    ;; at-place : Tree index -> Tree   the tree remembers where it stood: from the token at
    ;; `from` to the last one read
    (define (at-place tree from)
      (define a (vector-ref toks from))
      (define z (vector-ref toks (sub1 i)))
      (hash-set! places tree
                 (list (tok-line a) (tok-column a) (tok-offset a)
                       (- (+ (tok-offset z) (tok-span z)) (tok-offset a))))
      tree)
    ;; optional : (listof kind) (-> Tree) -> (listof Tree)   the part when its first token is next
    (define (optional kinds part) (if (at? kinds) (list (part)) '()))
    ;; separated : (-> Tree) -> (listof Tree)   x (/"," x)*
    (define (separated one)
      (let loop ([acc (list (one))])
        (cond [(at? '(|,|)) (take '|,|) (loop (cons (one) acc))]
              [else (reverse acc)])))
    ;; repeated : (listof kind) (-> Tree) -> (listof Tree)   x*, each begun by one of these kinds
    (define (repeated kinds one)
      (let loop ([acc '()])
        (if (at? kinds) (loop (cons (one) acc)) (reverse acc))))

    ;; ---- the map ------------------------------------------------------------------------------------
    ;; fml-doc : metadata* map-decl? metadata* (conceptmap | structure | imports | const)* fgroup*
    (define (fml-doc)
      (define before (repeated '(METADATA) metadata))
      (define declared (optional '(map) map-decl))
      (define after (repeated '(METADATA) metadata))
      (define declarations
        (let loop ([acc '()])
          (case (peek)
            [(conceptmap) (loop (cons (conceptmap) acc))]
            [(uses) (loop (cons (structure) acc))]
            [(imports) (loop (cons (imports) acc))]
            [(let) (loop (cons (const) acc))]
            [else (reverse acc)])))
      (define groups (repeated '(group) fgroup))
      (unless (= i n) (refuse))
      `(fml-doc ,@before ,@declared ,@after ,@declarations ,@groups))
    ;; metadata : METADATA
    (define (metadata)
      (define from i)
      (at-place (list 'metadata (take 'METADATA)) from))
    ;; map-decl : /"map" url /"=" (DELIM | identifier)
    (define (map-decl)
      (take 'map)
      (define address (url))
      (take '=)
      (list 'map-decl address (if (at? '(DELIM)) (take 'DELIM) (identifier))))
    ;; url : DELIM | BDELIM
    (define (url) (list 'url (take 'DELIM 'BDELIM)))
    ;; structure : /"uses" url structure-alias? /"as" model-mode
    (define (structure)
      (define from i)
      (take 'uses)
      (define address (url))
      (define alias (optional '(alias) structure-alias))
      (take 'as)
      (at-place `(structure ,address ,@alias ,(model-mode)) from))
    ;; structure-alias : /"alias" identifier
    (define (structure-alias) (take 'alias) (list 'structure-alias (identifier)))
    ;; model-mode : "source" | "queried" | "target" | "produced"
    (define (model-mode) (list 'model-mode (take-of model-modes)))
    ;; imports : /"imports" url
    (define (imports) (take 'imports) (list 'imports (url)))
    ;; const : /"let" identifier /"=" fp-expr /";"
    (define (const)
      (take 'let)
      (define name (identifier))
      (take '=)
      (define value (fp-expr))
      (take '|;|)
      (list 'const name value))

    ;; ---- an embedded concept map ---------------------------------------------------------------------
    ;; conceptmap : /"conceptmap" (DELIM | STRING) /"{" (cm-prefix | cm-unmapped | cm-mapping)* /"}"
    ;; `prefix` and `unmapped` are names too: before a `:` each is a mapping's source
    (define (conceptmap)
      (define from i)
      (take 'conceptmap)
      (define name (take 'DELIM 'STRING))
      (take '|{|)
      (define entries
        (let loop ([acc '()])
          (cond [(at? '(|}|)) (reverse acc)]
                [(eq? (peek 1) '|:|) (loop (cons (cm-mapping) acc))]
                [(at? '(prefix)) (loop (cons (cm-prefix) acc))]
                [(at? '(unmapped)) (loop (cons (cm-unmapped) acc))]
                [else (loop (cons (cm-mapping) acc))])))
      (take '|}|)
      (at-place `(conceptmap ,name ,@entries) from))
    ;; cm-prefix : /"prefix" identifier /"=" (DELIM | STRING)
    (define (cm-prefix)
      (take 'prefix)
      (define name (identifier))
      (take '=)
      (list 'cm-prefix name (take 'DELIM 'STRING)))
    ;; cm-unmapped : /"unmapped" /"for" identifier /"=" identifier
    (define (cm-unmapped)
      (take 'unmapped)
      (take 'for)
      (define name (identifier))
      (take '=)
      (list 'cm-unmapped name (identifier)))
    ;; cm-mapping : identifier /":" cm-code cm-op identifier /":" cm-code
    (define (cm-mapping)
      (define source (identifier))
      (take '|:|)
      (define code (cm-code))
      (define op (cm-op))
      (define target (identifier))
      (take '|:|)
      (list 'cm-mapping source code op target (cm-code)))
    ;; cm-code : identifier | DELIM | STRING
    (define (cm-code)
      (list 'cm-code (if (at? '(DELIM STRING)) (take 'DELIM 'STRING) (identifier))))
    ;; cm-op : "=" "=" | "=" | "!=" | "<=" | ">=" | "-" | "~" | "<" | ">"
    (define (cm-op)
      (define op (take-of concept-operators))
      (if (and (equal? op "=") (at? '(=)))
          (list 'cm-op op (take '=))
          (list 'cm-op op)))

    ;; ---- a group and its rules -----------------------------------------------------------------------
    ;; fgroup : /"group" identifier parameters extends-clause? type-mode? /"{" (frule | short-rule)* /"}"
    (define (fgroup)
      (define from i)
      (take 'group)
      (define name (identifier))
      (define params (parameters))
      (define extends (optional '(extends) extends-clause))
      (define mode (optional '(<<) type-mode))
      (take '|{|)
      (define rules (let loop ([acc '()]) (if (at? '(|}|)) (reverse acc) (loop (cons (group-rule) acc)))))
      (take '|}|)
      (at-place `(fgroup ,name ,params ,@extends ,@mode ,@rules) from))
    ;; parameters : /"(" parameter (/"," parameter)* /")"
    (define (parameters)
      (take '|(|)
      (define all (separated parameter))
      (take '|)|)
      (cons 'parameters all))
    ;; parameter : input-mode identifier param-type?
    ;; input-mode : "source" | "target" ; param-type : /":" identifier
    (define (parameter)
      (define mode (list 'input-mode (take 'source 'target)))
      (define name (identifier))
      `(parameter ,mode ,name ,@(optional '(|:|) (lambda () (take '|:|) (list 'param-type (identifier))))))
    ;; extends-clause : /"extends" identifier
    (define (extends-clause) (take 'extends) (list 'extends-clause (identifier)))
    ;; type-mode : /"<<" ("types" | "type" "+") /">>"
    (define (type-mode)
      (take '<<)
      (define mode (take 'types 'type))
      (define parts (if (equal? mode "type") (list mode (take '+)) (list mode)))
      (take '>>)
      (cons 'type-mode parts))

    ;; a rule of a group: frule | short-rule. Both begin `context ->`; the short form goes on
    ;; `context :`, which no rule's target does.
    (define (group-rule)
      (define from i)
      (define context (rule-context))
      (if (short-rule-ahead?) (short-rule context) (frule from context)))
    ;; short-rule-ahead? : -> boolean   after a context: `-> a.b.c :`
    (define (short-rule-ahead?)
      (and (eq? (peek) '->)
           (let loop ([k 1])
             (and (memq (peek k) identifier-kinds)
                  (case (peek (add1 k))
                    [(|.|) (loop (+ k 2))]
                    [(|:|) #t]
                    [else #f])))))
    ;; short-rule : rule-context /"->" rule-context /":" identifier (/"," identifier)* /";"
    (define (short-rule source)
      (take '->)
      (define target (rule-context))
      (take '|:|)
      (define elements (separated identifier))
      (take '|;|)
      `(short-rule ,source ,target ,@elements))
    ;; frule : rule-sources (/"->" rule-targets)? dependent? rule-name? /";"
    ;; (its first source's context already read, from the token at `from`)
    (define (frule [from i] [context (rule-context)])
      (define sources (rule-sources from context))
      (define targets (optional '(->) (lambda () (take '->) (rule-targets))))
      (define then (optional '(then) dependent))
      (define name (optional rule-name-kinds rule-name))
      (take '|;|)
      (at-place `(frule ,sources ,@targets ,@then ,@name) from))
    ;; rule-name : DELIM | STRING | IDENTIFIER | CALENDAR | "type" | "conceptmap" | "prefix" | "unmapped" | "for"
    (define (rule-name)
      (define from i)
      (at-place (list 'rule-name (take-of rule-name-kinds)) from))
    ;; rule-context : identifier (/"." identifier)*
    (define (rule-context) (cons 'rule-context (dotted)))
    ;; dotted : -> (listof Tree)   identifier (/"." identifier)*
    (define (dotted)
      (let loop ([acc (list (identifier))])
        (cond [(at? '(|.|)) (take '|.|) (loop (cons (identifier) acc))]
              [else (reverse acc)])))

    ;; ---- sources -------------------------------------------------------------------------------------
    ;; rule-sources : rule-source (/"," rule-source)*
    (define (rule-sources from context)
      (let loop ([acc (list (rule-source from context))])
        (cond [(at? '(|,|)) (take '|,|) (loop (cons (rule-source) acc))]
              [else (cons 'rule-sources (reverse acc))])))
    ;; rule-source : rule-context source-type? source-cardinality? source-default?
    ;;               source-list-mode? salias? where-clause? salias? check-clause? log-clause?
    (define (rule-source [from i] [context (rule-context)])
      (define type (optional '(|:|) source-type))
      (define cardinality (optional '(NUMBER) source-cardinality))
      (define default (optional '(default) source-default))
      (define mode (optional source-list-modes source-list-mode))
      (define alias (optional '(as) salias))
      (define where (optional '(where) where-clause))
      (define alias-after (optional '(as) salias))
      (define check (optional '(check) check-clause))
      (define log (optional '(log) log-clause))
      (at-place `(rule-source ,context ,@type ,@cardinality ,@default ,@mode ,@alias ,@where ,@alias-after ,@check ,@log)
                from))
    ;; source-type : /":" identifier
    (define (source-type) (take '|:|) (list 'source-type (identifier)))
    ;; source-cardinality : NUMBER /".." upper-bound ; upper-bound : NUMBER | "*"
    (define (source-cardinality)
      (define low (take 'NUMBER))
      (take '|..|)
      (list 'source-cardinality low (list 'upper-bound (take 'NUMBER '*))))
    ;; source-default : /"default" /"(" fp-expr /")"
    (define (source-default) (take 'default) (list 'source-default (in-parentheses)))
    ;; source-list-mode : "first" | "not_first" | "last" | "not_last" | "only_one"
    (define (source-list-mode) (list 'source-list-mode (take-of source-list-modes)))
    ;; salias : /"as" identifier
    (define (salias) (take 'as) (list 'salias (identifier)))
    ;; where-clause : /"where" open-expr
    (define (where-clause)
      (define from i)
      (take 'where)
      (at-place (list 'where-clause (open-expr)) from))
    ;; check-clause : /"check" open-expr
    (define (check-clause)
      (define from i)
      (take 'check)
      (at-place (list 'check-clause (open-expr)) from))
    ;; log-clause : /"log" /"(" fp-expr /")"
    (define (log-clause) (take 'log) (list 'log-clause (in-parentheses)))
    ;; in-parentheses : -> Tree   /"(" fp-expr /")"
    (define (in-parentheses)
      (take '|(|)
      (define e (fp-expr))
      (take '|)|)
      e)

    ;; ---- what a rule goes on to ----------------------------------------------------------------------
    ;; dependent : /"then" (gcall (/"," gcall)* rule-block? | rule-block)
    (define (dependent)
      (take 'then)
      (cons 'dependent
            (if (at? '(|{|))
                (list (rule-block))
                (let ([calls (separated gcall)])
                  (append calls (optional '(|{|) rule-block))))))
    ;; rule-block : /"{" frule* /"}"
    (define (rule-block)
      (take '|{|)
      (define rules (let loop ([acc '()]) (if (at? '(|}|)) (reverse acc) (loop (cons (frule) acc)))))
      (take '|}|)
      (cons 'rule-block rules))
    ;; gcall : identifier /"(" arg-list? /")"
    (define (gcall)
      (define from i)
      (at-place (call 'gcall) from))

    ;; ---- targets -------------------------------------------------------------------------------------
    ;; rule-targets : rule-target (/"," rule-target)*
    (define (rule-targets) (cons 'rule-targets (separated rule-target)))
    ;; rule-target : rule-context (/"=" transform)? salias? target-list-mode?
    ;;             | function-call salias?
    (define (rule-target)
      (define from i)
      (cond
        [(and (at? identifier-kinds) (eq? (peek 1) '|(|))
         (define invoked (function-call))
         (at-place `(rule-target ,invoked ,@(optional '(as) salias)) from)]
        [else
         (define context (rule-context))
         (define value (optional '(=) (lambda () (take '=) (transform))))
         (define alias (optional '(as) salias))
         (define mode (optional target-list-modes target-list-mode))
         (at-place `(rule-target ,context ,@value ,@alias ,@mode) from)]))
    ;; target-list-mode : "first" | "last" | "single" | "share" share-id? ; share-id : IDENTIFIER | CALENDAR
    ;; (a name after `share` is the rule shared with, never the rule's own name)
    (define (target-list-mode)
      (define from i)
      (define mode (take-of target-list-modes))
      (define shared (if (equal? mode "share") (optional '(IDENTIFIER CALENDAR) (lambda () (list 'share-id (take 'IDENTIFIER 'CALENDAR)))) '()))
      (at-place `(target-list-mode ,mode ,@shared) from))
    ;; transform : open-expr
    (define (transform)
      (define from i)
      (at-place (list 'transform (open-expr)) from))

    ;; ---- the FHIRPath cascade (fhirpath's rule names, so its lowering reads the trees) ---------------
    ;; binary : rule-name (-> Tree) (listof kind) -> Tree   operand (@op operand)*
    (define (binary rule operand ops)
      (let loop ([acc (list (operand))])
        (cond [(at? ops) (define op (take-of ops))
                         (loop (list* (operand) op acc))]
              [else (cons rule (reverse acc))])))
    ;; An expression is CLOSED (`fp-expr`: in brackets, or where mapping.g4 has `fhirPath`) or OPEN
    ;; (`open-expr`: a condition without parentheses, a transform — the rule's own words follow
    ;; it). They differ in one thing: at the top of an open expression `as` is no operator, it
    ;; names the variable. The trees of both carry the cascade's names, which the lowering reads.
    ;; fp-expr : implies-expr ; open-expr : open-implies
    (define (fp-expr) (list 'fp-expr (implies-expr #f)))
    (define (open-expr) (list 'fp-expr (implies-expr #t)))
    ;; implies-expr : or-expr (@implies-op or-expr)*
    (define (implies-expr open?) (binary 'implies-expr (lambda () (or-expr open?)) implies-ops))
    ;; or-expr : and-expr (@or-op and-expr)*
    (define (or-expr open?) (binary 'or-expr (lambda () (and-expr open?)) or-ops))
    ;; and-expr : membership-expr (@and-op membership-expr)*
    (define (and-expr open?) (binary 'and-expr (lambda () (membership-expr open?)) and-ops))
    ;; membership-expr : equality-expr (@membership-op equality-expr)*
    (define (membership-expr open?) (binary 'membership-expr (lambda () (equality-expr open?)) membership-ops))
    ;; equality-expr : inequality-expr (@equality-op inequality-expr)*
    (define (equality-expr open?) (binary 'equality-expr (lambda () (inequality-expr open?)) equality-ops))
    ;; inequality-expr : union-expr (@inequality-op union-expr)*
    (define (inequality-expr open?) (binary 'inequality-expr (lambda () (union-expr open?)) inequality-ops))
    ;; union-expr : type-expr (@union-op type-expr)*
    (define (union-expr open?) (binary 'union-expr (lambda () (type-expr open?)) union-ops))
    ;; type-expr : additive-expr (@type-op type-spec)* ; type-op : "is" | "as"
    ;; open-type : additive-expr (@open-type-op type-spec)* ; open-type-op : "is"
    ;; (each with `type-postfix? type-product* type-sum*` after a type-spec: what follows a type
    ;; test and binds tighter applies to the test, as fhirpath.g4's one left-recursive rule reads it)
    (define (type-expr open?)
      (define ops (if open? '(is) '(is as)))
      (let loop ([acc (list (additive-expr))])
        (cond [(at? ops) (define op (take-of ops))
                         (define spec (type-spec))
                         (define postfix (optional '(|[| |.|) type-postfix))
                         (define products (repeated multiplicative-ops type-product))
                         (define sums (repeated additive-ops type-sum))
                         (loop (append (reverse sums) (reverse products) postfix (list* spec op acc)))]
              [else (nested-type-expr (reverse acc))])))
    ;; type-postfix : (/"[" fp-expr /"]" | /"." (function-call | special-var)) postfix-tail*
    (define (type-postfix)
      (define first
        (cond [(at? '(|[|)) (take '|[|) (begin0 (fp-expr) (take '|]|))]
              [else (take '|.|) (if (at? special-kinds) (special-var) (function-call))]))
      `(type-postfix ,first ,@(postfix-tails)))
    ;; type-product : @multiplicative-op unary-expr
    (define (type-product)
      (define op (take-of multiplicative-ops))
      (list 'type-product op (unary-expr)))
    ;; type-sum : @additive-op multiplicative-expr
    (define (type-sum)
      (define op (take-of additive-ops))
      (list 'type-sum op (multiplicative-expr)))
    ;; type-spec : identifier (/"." identifier)*
    ;; (a `.` before a function's name or a `$this` is not the type's: it begins a type-tail)
    (define (type-spec)
      (let loop ([acc (list (identifier))])
        (cond [(and (at? '(|.|))
                    (not (memq (peek 1) special-kinds))
                    (not (and (memq (peek 1) identifier-kinds) (eq? (peek 2) '|(|))))
               (take '|.|)
               (loop (cons (identifier) acc))]
              [else (cons 'type-spec (reverse acc))])))
    ;; additive-expr : multiplicative-expr (@additive-op multiplicative-expr)*
    (define (additive-expr) (binary 'additive-expr multiplicative-expr additive-ops))
    ;; multiplicative-expr : unary-expr (@multiplicative-op unary-expr)*
    (define (multiplicative-expr) (binary 'multiplicative-expr unary-expr multiplicative-ops))
    ;; unary-expr : @polarity-op unary-expr | postfix-expr
    (define (unary-expr)
      (cond [(at? polarity-ops) (define sign (take-of polarity-ops))
                                (list 'unary-expr sign (unary-expr))]
            [else (list 'unary-expr (postfix-expr))]))
    ;; postfix-expr : primary postfix-tail*
    ;; postfix-tail : invocation | indexer ; indexer : /"[" fp-expr /"]"
    (define (postfix-expr) `(postfix-expr ,(primary) ,@(postfix-tails)))
    ;; postfix-tails : -> (listof Tree)   postfix-tail*
    (define (postfix-tails)
      (let loop ([acc '()])
        (case (peek)
          [(|.|) (loop (cons (list 'postfix-tail (invocation)) acc))]
          [(|[|) (take '|[|)
                 (define index (fp-expr))
                 (take '|]|)
                 (loop (cons (list 'postfix-tail (list 'indexer index)) acc))]
          [else (reverse acc)])))
    ;; invocation : /"." (function-call | member | special-var)
    (define (invocation)
      (take '|.|)
      (list 'invocation
            (cond [(at? special-kinds) (special-var)]
                  [(eq? (peek 1) '|(|) (function-call)]
                  [else (member)])))
    ;; primary : literal | function-call | member | special-var | external-constant
    ;;         | /"(" fp-expr /")"
    (define (primary)
      (list 'primary
            (case (peek)
              [(NUMBER STRING DELIM BOOL DATE DATETIME TIME |{|) (literal)]
              [($this $index $total) (special-var)]
              [(EXTERNAL) (list 'external-constant (take 'EXTERNAL))]
              [(|(|) (in-parentheses)]
              [else (if (eq? (peek 1) '|(|) (function-call) (member))])))
    ;; function-call : identifier /"(" arg-list? /")"
    (define (function-call) (call 'function-call))
    ;; call : rule-name -> Tree   identifier /"(" arg-list? /")", a function's or a group's
    ;; arg-list : fp-expr (/"," fp-expr)*
    (define (call rule)
      (define name (identifier))
      (take '|(|)
      (define arguments (if (at? '(|)|)) '() (list (cons 'arg-list (separated fp-expr)))))
      (take '|)|)
      `(,rule ,name ,@arguments))
    ;; member : identifier
    (define (member) (list 'member (identifier)))
    ;; special-var : "$this" | "$index" | "$total"
    (define (special-var) (list 'special-var (take-of special-kinds)))
    ;; identifier : IDENTIFIER | BDELIM | a keyword that is also a name
    (define (identifier) (list 'identifier (take-of identifier-kinds)))
    ;; literal : quantity | STRING | DELIM | BOOL | DATE | DATETIME | TIME | "{" "}"
    (define (literal)
      (case (peek)
        [(NUMBER) (list 'literal (quantity))]
        [(|{|) (define open (take '|{|))
               (list 'literal open (take '|}|))]
        [else (list 'literal (take-of literal-kinds))]))
    ;; quantity : NUMBER unit? ; unit : CALENDAR | STRING
    ;; (a calendar word or a string after the number is its unit, never a rule's name; no other
    ;; name is a unit)
    (define (quantity)
      (define number (take 'NUMBER))
      `(quantity ,number ,@(optional unit-kinds (lambda () (list 'unit (take-of unit-kinds))))))

    (cons (fml-doc) places)))

(module+ test
  (require rackunit (only-in "lexer.rkt" tokenize))
  ;; tokens : string -> (listof Token)   a text's tokens
  (define (tokens text) (tokenize text))
  (define (tree text) (let ([r (descend (tokens text))]) (if (refused? r) r (car r))))
  (define (in-group . rules) (string-append "group g(source s, target t) { " (apply string-append rules) " }"))
  ;; rules-of : string -> (listof Tree)   the rules of the one group of a map
  (define (rules-of text) (cdddr (cadr (tree text))))
  (define (literal-of expr)                                  ; down the cascade's one-part nodes
    (let loop ([e expr]) (if (and (pair? e) (eq? (car e) 'literal)) e (loop (cadr e)))))

  ;; no text is the empty map; cut tokens are left out and repetitions spliced in
  (check-equal? (tree "") '(fml-doc))
  (check-equal? (tree "/// url = 'u'\nmap \"u\" = n uses \"s\" alias S as source imports \"i\"")
                '(fml-doc (metadata " url = 'u'") (map-decl (url "u") (identifier n))
                          (structure (url "s") (structure-alias (identifier S)) (model-mode "source"))
                          (imports (url "i"))))
  (check-equal? (tree "group g(source s : A, target t) extends h <<type+>> { }")
                '(fml-doc (fgroup (identifier g)
                                  (parameters (parameter (input-mode "source") (identifier s) (param-type (identifier A)))
                                              (parameter (input-mode "target") (identifier t)))
                                  (extends-clause (identifier h)) (type-mode "type" "+"))))
  ;; a rule and the short form, told apart at the `:` after the target
  (check-equal? (rules-of (in-group "s.a -> t.b: c, d;"))
                '((short-rule (rule-context (identifier s) (identifier a)) (rule-context (identifier t) (identifier b))
                              (identifier c) (identifier d))))
  (check-match (rules-of (in-group "s.a : code 0..* first as v -> t.b = v as w share, f(v) as x then g(v, w) { v -> w; } \"n\";"))
               (list (list 'frule
                           (list 'rule-sources
                                 (list 'rule-source '(rule-context (identifier s) (identifier a))
                                       '(source-type (identifier code)) '(source-cardinality "0" (upper-bound "*"))
                                       '(source-list-mode "first") '(salias (identifier v))))
                           (list 'rule-targets
                                 (list 'rule-target '(rule-context (identifier t) (identifier b)) (cons 'transform _)
                                       '(salias (identifier w)) '(target-list-mode "share"))
                                 (list 'rule-target (list 'function-call '(identifier f) (cons 'arg-list _)) '(salias (identifier x))))
                           (list 'dependent (list 'gcall '(identifier g) (cons 'arg-list _)) (list 'rule-block (cons 'frule _)))
                           '(rule-name "n"))))
  ;; a concept map: `prefix` and `unmapped` are names before a `:`
  (check-equal? (tree "conceptmap \"c\" { prefix s = \"http://s\" unmapped for s = provided s:a == prefix:\"b\" unmapped:x - s:y }")
                '(fml-doc (conceptmap "c" (cm-prefix (identifier s) "http://s") (cm-unmapped (identifier s) (identifier provided))
                                      (cm-mapping (identifier s) (cm-code (identifier a)) (cm-op "=" "=") (identifier "prefix") (cm-code "b"))
                                      (cm-mapping (identifier "unmapped") (cm-code (identifier x)) (cm-op "-") (identifier s) (cm-code (identifier y))))))

  ;; where a tree stood: its first token to its last, the cut ones included
  (let* ([text "group g(source s, target t) {\n  s.a as v where (v = 1) -> t.b = (v) \"n\";\n}"]
         [answer (descend (tokens text))]
         [rule (car (cdddr (cadr (car answer))))])
    (define (place-of node) (hash-ref (cdr answer) node #f))
    (define (text-at node) (let ([p (place-of node)]) (substring text (sub1 (caddr p)) (+ (sub1 (caddr p)) (cadddr p)))))
    (check-equal? (place-of rule) '(2 2 33 40))
    (check-equal? (text-at rule) "s.a as v where (v = 1) -> t.b = (v) \"n\";")
    (define source (cadr (cadr rule)))
    (check-equal? (text-at source) "s.a as v where (v = 1)")
    (check-equal? (text-at (cadddr source)) "where (v = 1)")
    (define target (cadr (caddr rule)))
    (check-equal? (text-at target) "t.b = (v)")
    (check-equal? (text-at (caddr target)) "(v)")
    (check-equal? (text-at (cadddr rule)) "\"n\"")
    (check-equal? (text-at (cadr (car answer))) text))

  ;; a number's unit is the name or the string after it; a keyword is never one
  (define (quantity-of rule) (cadr (literal-of (cadr (caddr (cadr (caddr rule)))))))     ; a rule's first target's value
  (check-equal? (quantity-of (car (rules-of (in-group "s -> t.a = 5 days;")))) '(quantity "5" (unit days)))
  (check-equal? (quantity-of (car (rules-of (in-group "s -> t.a = 5 'kg';")))) '(quantity "5" (unit "kg")))
  (check-equal? (quantity-of (car (rules-of (in-group "s -> t.a = 5 days named;")))) '(quantity "5" (unit days)))
  (check-match (car (rules-of (in-group "s -> t.a = 5 first;")))                          ; the list mode
               (list 'frule _ (list 'rule-targets (list 'rule-target _ _ '(target-list-mode "first")))))
  (check-match (car (rules-of (in-group "s -> t.a = 5 as v;")))                           ; the alias
               (list 'frule _ (list 'rule-targets (list 'rule-target _ _ '(salias (identifier v))))))
  (check-match (car (rules-of (in-group "s where 5 in in -> t;")))                        ; 5 in `in`
               (list 'frule (list 'rule-sources (list 'rule-source _ (list 'where-clause (list 'fp-expr (list 'implies-expr (list 'or-expr (list 'and-expr (list 'membership-expr _ "in" _)))))))) _))
  (check-equal? (tree (in-group "s where (5 in) -> t;")) (refused 15))                 ; `in` wants an operand
  ;; a name after `share` is the rule shared with
  (check-match (car (rules-of (in-group "s -> t share x;")))
               (list 'frule _ (list 'rule-targets (list 'rule-target _ '(target-list-mode "share" (share-id x))))))
  (check-match (car (rules-of (in-group "s -> t share x \"n\";")))
               (list 'frule _ (list 'rule-targets (list 'rule-target _ '(target-list-mode "share" (share-id x)))) '(rule-name "n")))
  (check-match (car (rules-of (in-group "s -> t share \"n\";")))
               (list 'frule _ (list 'rule-targets (list 'rule-target _ '(target-list-mode "share"))) '(rule-name "n")))

  ;; a refusal names the first token no map could hold there; the end of the text counts as one
  (check-equal? (tree "map oops") (refused 1))
  (check-equal? (tree "group g(source s) {") (refused 7))
  (check-equal? (tree "group g(source s) { s -> ; }") (refused 9))
  (check-equal? (tree "group g(source s) { s where ; }") (refused 9))
  (check-equal? (tree "group g(source s) { s as v -> t : a; }") (refused 12))
  (check-equal? (tree "uses \"s\" as source map \"u\" = n") (refused 4))
  ;; a keyword that is a name is the keyword where it can be: `check check` checks `check`
  (check-equal? (tree "group g(source s) { s where 5 check check check; }") (refused 12)))
