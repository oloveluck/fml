#lang racket/base

;;; ir-generate.rkt — maps generated over the language's forms, for the differential harness
;;; (ir-harness.rkt): Csmith-style, mostly well-formed and well-scoped, with what the corpora reach
;;; too seldom — every list mode, cardinalities, defaults, `where`/`check`/`log`, every transform
;;; (and one that is none), shared targets, `types` groups, `extends`, calls of groups that are and
;;; are not there, with the wrong number of arguments, nested rules, constants, an embedded concept
;;; map, bare `evaluate`/`create` targets — over two worlds:
;;;   logical  models of this module's own (GL, GLI -> GR, GRI: logical StructureDefinitions given as
;;;            the data source), sources made at random, some of their values of the wrong type
;;;   fhir     a QuestionnaireResponse to a Patient or an Observation (R5's types)
;;; A map is made as TEXT and parsed (so its rules have places), and is one rule to a line, so a
;;; difference shrinks (fhir/ir/harness `shrink`) by lines and the source by its elements.
;;; `generated-cases : seed n -> (listof MapCase)`

(require racket/list racket/string racket/match json
         fml/parser/ast
         (only-in fml/parser/parse parse-fml)
         (only-in fhir/result/result ok? ok-value)
         "ir-harness.rkt")

(provide generated-cases logical-models case-of map-lines shrink-candidates)

;; ---- the logical world ----------------------------------------------------------------------
;; A Model is (list name url (list (list element type max) …))
(define models
  '(("GL" "http://gen/GL" (("a" "string" "1") ("b" "integer" "1") ("c" "boolean" "1") ("d" "code" "1") ("e" "string" "*")
                           ("q" "Quantity" "1") ("k" "CodeableConcept" "1") ("n" "GLI" "*") ("m" "GLI" "1")))
    ("GLI" "http://gen/GLI" (("x" "string" "1") ("y" "integer" "1") ("z" "string" "*")))
    ("GR" "http://gen/GR" (("a" "integer" "1") ("b" "string" "1") ("c" "boolean" "1") ("d" "code" "1") ("e" "string" "*")
                           ("f" "string" "1") ("q" "Quantity" "1") ("k" "CodeableConcept" "1") ("n" "GRI" "*") ("m" "GRI" "1")))
    ("GRI" "http://gen/GRI" (("x" "string" "1") ("y" "decimal" "1") ("z" "string" "*")))))

;; logical-models : -> (listof StructureDefinition)
(define (logical-models)
  (for/list ([m (in-list models)])
    (match-define (list name url elements) m)
    (hasheq 'resourceType "StructureDefinition" 'url url 'name name 'kind "logical" 'type name 'status "draft"
            'abstract #f 'derivation "specialization" 'baseDefinition "http://hl7.org/fhir/StructureDefinition/Base"
            'differential
            (hasheq 'element
                    (cons (hasheq 'path name 'min 0 'max "1")
                          (for/list ([e (in-list elements)])
                            (match-define (list el type max) e)
                            (define model (assoc type models))
                            (hasheq 'path (string-append name "." el) 'min 0 'max max
                                    'type (list (if model (hasheq 'code type 'profile (list (cadr model))) (hasheq 'code type))))))))))

;; elements-of : type-name -> (listof (list element type max))
(define (elements-of type)
  (case type
    [("GL" "GLI" "GR" "GRI") (caddr (assoc type models))]
    [("QuestionnaireResponse") '(("id" "id" "1") ("status" "code" "1") ("authored" "dateTime" "1") ("item" "QRItem" "*") ("subject" "Reference" "1"))]
    [("QRItem") '(("linkId" "string" "1") ("text" "string" "1") ("answer" "QRAnswer" "*") ("item" "QRItem" "*"))]
    [("QRAnswer") '(("value" "*" "1"))]
    [("Patient") '(("id" "id" "1") ("gender" "code" "1") ("birthDate" "date" "1") ("active" "boolean" "1") ("name" "HumanName" "*")
                   ("telecom" "ContactPoint" "*") ("maritalStatus" "CodeableConcept" "1") ("deceased" "*" "1"))]
    [("Observation") '(("id" "id" "1") ("status" "code" "1") ("code" "CodeableConcept" "1") ("component" "ObsComponent" "*")
                       ("value" "*" "1") ("effective" "*" "1") ("note" "Annotation" "*") ("subject" "Reference" "1"))]
    [("ObsComponent") '(("code" "CodeableConcept" "1") ("value" "*" "1"))]
    [("HumanName") '(("family" "string" "1") ("given" "string" "*") ("text" "string" "1") ("use" "code" "1"))]
    [("Annotation") '(("text" "markdown" "1"))]
    [else '()]))

;; ---- the random choices ----------------------------------------------------------------------
(define (pick xs) (list-ref xs (random (length xs))))
(define (chance p) (< (random) p))
(define (some-of xs p) (filter (lambda (_) (chance p)) xs))

;; A Var is (list name type): a source or target variable and the type of what it holds
;; ("*" not known; a primitive type's name)
(define primitive-types '("string" "integer" "boolean" "code" "decimal" "id" "dateTime" "date" "markdown" "*"))

(define (lit-for type)
  (case type
    [("integer") (pick '("1" "42" "-3"))]
    [("decimal") (pick '("1.5" "2"))]
    [("boolean") (pick '("true" "false"))]
    [else (pick '("'x'" "'12'" "'abc'" "'a b'" "'1990-02-03'"))]))

;; condition : Var|#f (listof Var) -> String   a FHIRPath condition over the candidate
(define (condition v vars)
  (define els (if v (elements-of (cadr v)) '()))
  (pick (append
         (list "true" "false" "1 = 1" "{}" "(1 | 2)" "'x'")
         (if v (list (format "~a.exists()" (car v)) (format "~a.empty()" (car v)) (format "$this = ~a" (car v))
                     (format "~a.toString().length() < ~a" (car v) (random 6)) (format "~a.matches('[0-9]+')" (car v))
                     (format "~a.isInteger()" (car v))) '())
         (for/list ([e (in-list els)]) (format "~a.exists()" (car e)))
         (for/list ([e (in-list els)] #:when (member (cadr e) '("string" "code"))) (format "~a = ~a" (car e) (lit-for "string")))
         (for/list ([o (in-list vars)]) (format "%~a.exists()" (car o))))))

;; expression : (listof Var) -> String   a FHIRPath value over the variables
(define (expression vars)
  (define v (and (pair? vars) (pick vars)))
  (pick (append (list "'lit'" "1 + 2" "today().toString().length() > 0" "{}" "('a' | 'b')" "now().empty()")
                (if v (list (car v) (format "~a.toString()" (car v)) (format "~a + 'x'" (car v)) (format "~a.value" (car v))
                            (format "~a.first()" (car v)) (format "~a.code" (car v)))
                    '()))))

;; transform : (listof Var) (listof Var) -> String   what a target is set to
(define current-conceptmap? (make-parameter #f))
(define (transform svars tvars)
  (define v (and (pair? svars) (car (pick svars))))
  (define t (and (pair? tvars) (car (pick tvars))))
  (if (chance 0.8) (safe-transform v t svars) (any-transform v t svars tvars)))
;; safe-transform : what rarely fails
(define (safe-transform v t svars)
  (pick (append (list (lit-for "string") (lit-for "integer") (lit-for "boolean") (format "(~a)" (expression svars))
                      "c('http://s', 'a')" "cc('http://s', 'a', 'A')" "cc('text')" "uuid()" "qty('5 mg')" "id('http://ids', 'x', 'MR')"
                      "cp('a@b.org')" "copy('x')" "truncate('abcdef', 2)" "append('a', 1, true)" "create('Coding')")
                (if v (list v v v (format "copy(~a)" v) (format "append(~a, '-x')" v) (format "truncate(~a, 2)" v)
                            (format "(~a)" v) (format "evaluate(~a, ~a)" v (expression svars)))
                    '())
                (if (and v (current-conceptmap?)) (list (format "translate(~a, '#cm', 'code')" v) (format "translate(~a, '#cm', 'Coding')" v)) '()))))
;; any-transform : every form, those that fail too
(define (any-transform v t svars tvars)
  (pick (append
         (list (lit-for "string") (lit-for "integer") (lit-for "boolean")
               (format "(~a)" (expression svars))
               "create('Coding')" "create('Quantity')" "create('GRI')" "create('Patient')" "create()"
               "c('http://s', 'a')" "c('http://s', 'a', 'A')" "cc('text')" "cc('http://s', 'a', 'A')" "cc('http://s')"
               "qty('5 mg')" "qty('<3.5 kg')" "qty('nothing')" "uuid()" "nosuch(1)" "id('http://ids', 'x', 'MR')"
               "cp('a@b.org')" "cp('555-1234')" "cp('phone', '1')" "escape('a\"b', 'plain', 'json')" "escape('x', 'java', 'nope')"
               "copy(true)" "copy('x')" "cast(true, 'integer')" "cast('12', 'integer')" "truncate('abcdef', 2)" "append('a', 1, true)")
         (if v (list v v (format "copy(~a)" v) (format "cast(~a)" v) (format "cast(~a, 'integer')" v) (format "cast(~a, 'string')" v)
                     (format "truncate(~a, 2)" v) (format "append(~a, '-x')" v) (format "c('http://s', ~a)" v)
                     (format "cc('http://s', ~a)" v) (format "qty(~a, 'mg')" v) (format "qty(~a, 'mm[Hg]', 'http://unitsofmeasure.org', 'mm[Hg]')" v)
                     (format "id('http://ids', ~a)" v) (format "cp(~a)" v) (format "escape(~a, 'json', 'java')" v)
                     (format "translate(~a, '#cm', 'code')" v) (format "translate(~a, '#cm', 'Coding')" v)
                     (format "translate(~a, '#cm', 'CodeableConcept')" v) (format "translate(~a, '#none', 'code')" v)
                     (format "evaluate(~a, ~a)" v (expression svars)) (format "reference(~a)" v) (format "pointer(~a)" v))
             '())
         (if t (list t (format "reference(~a)" t) (format "pointer(~a)" t)) '()))))

;; A Gen is (gen world nested-depth names): what a rule is made in
(struct gen (world depth counter calls?))
(define (fresh g prefix) (set-box! (gen-counter g) (add1 (unbox (gen-counter g)))) (format "~a~a" prefix (unbox (gen-counter g))))

;; source-clause : Gen (listof Var) -> (values String Var|#f)   a source and the variable it binds
(define (source-clause g svars)
  (define ctx (pick svars))
  (define els (elements-of (cadr ctx)))
  (define el (and (pair? els) (chance 0.85) (pick (append els (if (chance 0.05) '(("nope" "string" "1")) '())))))
  (define type (if el (cadr el) (cadr ctx)))
  (define var (and (chance 0.85) (fresh g "v")))
  (define text
    (string-append
     (car ctx) (if el (string-append "." (car el)) "")
     (if (and el (chance 0.08)) (string-append " : " (pick (list (cadr el) "string" "integer" "GLI" "Coding"))) "")
     (if (chance 0.06) (pick '(" 0..1" " 1..1" " 1..*" " 0..*" " 2..3")) "")
     (if (chance 0.07) (string-append " default (" (lit-for type) ")") "")
     (if (chance 0.15) (string-append " " (pick '("first" "last" "not_first" "not_last" "only_one"))) "")
     (if var (string-append " as " var) "")
     (if (chance 0.3) (string-append " where (" (condition (and var (list var type)) svars) ")") "")
     (if (chance 0.08) (string-append " check (" (condition (and var (list var type)) svars) ")") "")
     (if (chance 0.05) (string-append " log (" (if var var (car ctx)) ")") "")))
  (values text (and var (list var type))))

;; target-clause : Gen (listof Var) (listof Var) Boolean -> (values String Var|#f)
(define (target-clause g svars tvars implicit-ok?)
  (define var (and (chance 0.35) (fresh g "t")))
  (cond
    [(or (null? tvars) (chance 0.06))
     ;; a bare transform: evaluate / create, its value bound
     (define v (or var (fresh g "b")))
     (values (string-append (if (and (pair? svars) (chance 0.6)) (format "evaluate(~a, ~a)" (car (pick svars)) (expression svars)) "create('Coding')")
                            " as " v)
             (list v "*"))]
    [else
     (define ctx (pick tvars))
     (define els (elements-of (cadr ctx)))
     (define el1 (and (pair? els) (pick (append els (if (chance 0.04) '(("nope" "string" "1")) '())))))
     (define el2 (and el1 (chance 0.1) (let ([more (elements-of (cadr el1))]) (and (pair? more) (pick more)))))
     (define path (string-append (car ctx) (if el1 (string-append "." (car el1)) "") (if el2 (string-append "." (car el2)) "")))
     (define type (cond [el2 (cadr el2)] [el1 (cadr el1)] [else (cadr ctx)]))
     (values (string-append path
                            (if (and implicit-ok? (chance 0.3)) "" (string-append " = " (transform svars tvars)))
                            (if var (string-append " as " var) "")
                            (if (and el1 (chance 0.07)) (pick '(" share" " share sh1" " share sh2")) ""))
             (and var (list var type)))]))

;; rule : Gen (listof Var) (listof Var) -> String   one rule, on one line
(define (rule g svars tvars)
  (define nsrc (if (chance 0.12) 2 1))
  (define-values (sources svars*)
    (for/fold ([acc '()] [vs svars] #:result (values (reverse acc) vs)) ([_ (in-range nsrc)])
      (define-values (text v) (source-clause g vs))
      (values (cons text acc) (if v (cons v vs) vs))))
  (define ntgt (pick '(0 1 1 1 2 2 3)))
  (define-values (targets tvars*)
    (for/fold ([acc '()] [vs tvars] #:result (values (reverse acc) vs)) ([i (in-range ntgt)])
      (define-values (text v) (target-clause g svars* vs (= ntgt 1)))
      (values (cons text acc) (if v (cons v vs) vs))))
  (define calls
    (if (and (gen-calls? g) (chance 0.25))
        (let ([s (and (pair? svars*) (car (pick svars*)))] [t (and (pair? tvars*) (car (pick tvars*)))])
          (pick (append (if (and s t) (list (format "~a(~a, ~a)" (pick '("plain" "inner" "inner" "plain")) s t)) '())
                        (if s (list (format "plain(~a)" s) (format "nope(~a)" s)) '())
                        (if t (list (format "plain('lit', ~a)" t) (format "plain((1 + 1), ~a)" t)) '()))))
        #f))
  (define nested
    (and (not calls) (< (gen-depth g) 2) (chance 0.2)
         (let ([g* (gen (gen-world g) (add1 (gen-depth g)) (gen-counter g) (gen-calls? g))])
           (string-join (for/list ([_ (in-range (add1 (random 2)))]) (rule g* svars* tvars*)) " "))))
  (string-append (string-join sources ", ")
                 (if (pair? targets) (string-append " -> " (string-join targets ", ")) "")
                 (cond [calls (string-append " then " calls)]
                       [nested (string-append " then { " nested " }")]
                       [else ""])
                 (if (chance 0.3) (format " \"r~a\"" (fresh g "")) "")
                 ";"))

;; map-text : Natural World -> String   a map of the world, one rule to a line
(define (map-text i world) (parameterize ([current-conceptmap? (chance 0.3)]) (map-text* i world)))
(define (map-text* i world)
  ;; only the entry group and its parent call groups (a group that calls itself never ends)
  (define g (gen world 0 (box 0) #t))
  (define g-leaf (gen world 0 (gen-counter g) #f))
  (define-values (src-type tgt-type) (if (eq? world 'logical) (values "GL" "GR") (values "QuestionnaireResponse" (pick '("Patient" "Observation")))))
  (define (rules n svars tvars [g g]) (for/list ([_ (in-range n)]) (string-append "  " (rule g svars tvars))))
  (define main-vars (list (list "src" src-type)))
  (define let? (chance 0.2))
  (define tmain (list (list "tgt" tgt-type)))
  (string-join
   (append
    (list (format "map \"http://gen/map~a\" = \"gen~a\"" i i))
    (if (eq? world 'logical)
        (list "uses \"http://gen/GL\" alias GL as source" "uses \"http://gen/GLI\" alias GLI as source"
              "uses \"http://gen/GR\" alias GR as target" "uses \"http://gen/GRI\" alias GRI as target")
        (list "uses \"http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse\" alias QuestionnaireResponse as source"
              (format "uses \"http://hl7.org/fhir/StructureDefinition/~a\" alias ~a as target" tgt-type tgt-type)))
    (if let? (list (format "let k = ~a;" (lit-for "string"))) '())
    (if (current-conceptmap?) (list "conceptmap \"cm\" {" "  prefix s = \"http://s\"" "  prefix t = \"http://t\"" "  s:x == t:\"y\"" "  s:abc == t:z" "}") '())
    (list (format "group main(source src : ~a, target tgt : ~a)~a {" src-type tgt-type (if (chance 0.15) " extends base" "")))
    (rules (add1 (random 5)) (if (and let? (chance 0.5)) (cons (list "k" "string") main-vars) main-vars) tmain)
    (list "}")
    (list "group plain(source s, target t) {")
    (rules (random 3) (list (list "s" "*")) (list (list "t" "*")) g-leaf)
    (list "}")
    (if (eq? world 'logical)
        (append (list "group inner(source s : GLI, target t : GRI) <<types>> {")
                (rules (random 3) (list (list "s" "GLI")) (list (list "t" "GRI")) g-leaf)
                (list "}"))
        (append (list "group inner(source s : QRItem, target t : HumanName) {")
                (rules (random 2) (list (list "s" "QRItem")) (list (list "t" "HumanName")) g-leaf)
                (list "}")))
    (if (chance 0.3)
        (append (list "group str(source s : string, target t : string) <<type+>> {" "  s.value as v -> t.value = append(v, '!');" "}")) '())
    (list (format "group base(source src : ~a, target tgt : ~a) {" src-type tgt-type))
    (rules (random 2) main-vars tmain)
    (list "}"))
   "\n"))

;; ---- sources ------------------------------------------------------------------------------
;; value-of : type depth -> JSON   a value of the type, sometimes of another
(define (value-of type depth)
  (define (wrong) (pick (list "x" 7 #t (hasheq) "1990-02-30")))
  (cond
    [(chance 0.07) (wrong)]
    [else
     (case type
       [("string" "code" "markdown" "id") (pick '("x" "12" "abc" "a b" "female" "1990-02-03" "  7 "))]
       [("integer") (pick '(1 42 -3 0))]
       [("decimal") (pick '(1.5 2))]
       [("boolean") (pick '(#t #f))]
       [("Quantity") (hasheq 'value (pick '(1 2.5)) 'unit "mg")]
       [("CodeableConcept") (hasheq 'coding (list (hasheq 'system "http://s" 'code (pick '("x" "abc")))) 'text "t")]
       [("GLI") (object-of "GLI" depth)]
       [else (pick '("x" 1))])]))
(define (object-of type depth)
  (for*/hasheq ([e (in-list (elements-of type))] #:when (chance 0.6)
                [v (in-value (if (equal? (caddr e) "*")
                                 (for/list ([_ (in-range (add1 (random 3)))]) (value-of (cadr e) (add1 depth)))
                                 (value-of (cadr e) (add1 depth))))])
    (values (string->symbol (car e)) v)))

(define (qr-of)
  (define (answer) (pick (list (hasheq 'valueString (pick '("female" "male" "x" "12"))) (hasheq 'valueCoding (hasheq 'system "http://s" 'code "x"))
                               (hasheq 'valueInteger 5) (hasheq 'valueDate "1990-02-03") (hasheq 'valueDate "01/05/1950") (hasheq 'valueBoolean #t)
                               (hasheq 'valueQuantity (hasheq 'value 120 'unit "mmHg")))))
  (define (item d) (hasheq* 'linkId (pick '("name" "gender" "birthDate" "x" "systolic")) 'text "t"
                            'answer (and (chance 0.8) (for/list ([_ (in-range (add1 (random 2)))]) (answer)))
                            'item (and (< d 1) (chance 0.3) (list (item (add1 d))))))
  (hasheq* 'resourceType "QuestionnaireResponse" 'id (and (chance 0.8) "qr1") 'status "completed"
           'authored (and (chance 0.5) "2025-03-01T10:00:00Z") 'subject (and (chance 0.5) (hasheq 'reference "Patient/p1"))
           'item (for/list ([_ (in-range (random 5))]) (item 0))))
(define (hasheq* . kv)
  (let loop ([kv kv] [h (hasheq)]) (if (null? kv) h (loop (cddr kv) (if (cadr kv) (hash-set h (car kv) (cadr kv)) h)))))

;; ---- cases -------------------------------------------------------------------------------
;; case-of : String String World JSON -> MapCase | #f   a map text and a source (#f: no parse)
(define (case-of name text world source)
  (define r (parse-fml text #:source name))
  (and (ok? r) (mcase name (ok-value r) (if (eq? world 'logical) (logical-models) '()) source)))

;; generated-cases : Natural Natural -> (listof MapCase)   n maps (each over a source of its world)
;; made from the seed; those that do not parse left out
(define (generated-cases seed n)
  (random-seed seed)
  (for*/list ([i (in-range n)]
              [world (in-value (if (chance 0.6) 'logical 'fhir))]
              [text (in-value (map-text i world))]
              [c (in-value (case-of (format "gen~a" i) text world
                                    (if (eq? world 'logical) (hash-set (object-of "GL" 0) 'resourceType "GL") (qr-of))))]
              #:when c)
    c))

;; ---- shrinking ---------------------------------------------------------------------------------
;; map-lines : MapCase -> (listof String)   the map's text, a line each (one rule to a line)
(define (map-lines c) (string-split ((dynamic-require 'fml/print 'fml->text) (mcase-map c)) "\n"))

;; shrink-candidates : (cons (listof String) JSON) -> (listof (cons (listof String) JSON))   a line
;; left out, or an element of the source
(define (shrink-candidates v)
  (match-define (cons lines source) v)
  (append (for/list ([i (in-range (length lines))]) (cons (append (take lines i) (drop lines (add1 i))) source))
          (if (hash? source)
              (for/list ([k (in-list (hash-keys source))] #:unless (eq? k 'resourceType)) (cons lines (hash-remove source k)))
              '())))
