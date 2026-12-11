#lang racket/base

;;; ir/lower.rkt — an FML map lowered to a map-program (fhir/ir/map; docs/core-ir.md phase 4).
;;;
;;; What the engine (transform.rkt) resolves at every run is resolved here, once: the groups of the
;;; map and of its imports in the order a call finds them (a call names its callee by index), a
;;; group's parent, a parameter's type, the element path of a target at its dots, which rules are
;;; the simple form (`src.x -> tgt.x`), which names are bound where they are used, and each FHIRPath
;;; expression with the names it can read. Each part keeps its ORIGIN, the node of the map it came
;;; from: the engine's records (`current-empty-targets`) and messages name those nodes, and the
;;; back ends name them too, so a run through the IR says what the engine says.
;;;
;;; A FHIRPath expression is a Site: its program is FHIRPath's own lowering (fhirpath/ir `lowered`,
;;; verified there) of the expression with the heads bound where it stands made externals, for no
;;; particular focus type: the back ends run each site through FHIRPath's IR entry, which lowers it
;;; for the type of the focus it meets (fhirpath-procedure) — what the engine does.
;;; Positions: a rule's and a group's place (fhir/diagnostic `attached-loc`) as the IR's Loc when it
;;; is one (a source that is a path, a place with a part missing: #f, and the back ends ask the origin).

(require racket/match racket/list racket/string
         fml/parser/ast
         (submod fml/transform internal)
         (only-in fml/transform url-leaf uses-types)
         fhir/ir/ast fhir/ir/map
         (only-in fhirpath/ir lowered)
         (only-in fhir/diagnostic attached-loc loc loc? loc-source loc-line loc-column loc-position loc-span))

(provide lower-map ir-loc-of loc-of-ir)

;; lower-map : fml-map Ctx -> MapBody   the map run in the context the engine makes for it (its
;; imports resolved, its `uses` registered: ctx-types, ctx-maps); constants by the names declared
(define (lower-map m c)
  (define groups (all-groups c))
  (define constant-names
    (remove-duplicates (for*/list ([im (in-list (ctx-maps c))] [k (in-list (fml-map-constants im))]) (car k))))
  (define (index-of-name name)
    (for/first ([g (in-list groups)] [i (in-naturals)] #:when (equal? (fml-group-name g) name)) i))
  (map-body
   (for/list ([g (in-list groups)]) (lower-group g c index-of-name constant-names))
   (for*/list ([im (in-list (ctx-maps c))] [k (in-list (fml-map-constants im))])
     (map-constant (car k) (lower-site (cdr k) constant-names)))))

;; lower-group : fml-group Ctx (String -> Index|#f) (listof String) -> MapGroup
(define (lower-group g c index-of-name constants)
  (define params (for/list ([p (in-list (fml-group-params g))])
                   (map-param (fml-param-mode p) (fml-param-name p) (fml-param-type p) (type-sym c (fml-param-type p)))))
  (define scope (append (map map-param-name params) constants))
  (map-group (fml-group-name g) params
             (and (fml-group-extends g) (index-of-name (fml-group-extends g)))
             (or (fml-group-flags g) (list))
             (for/list ([r (in-list (fml-group-rules g))]) (lower-rule r scope index-of-name))
             g (ir-loc-of g)))

;; lower-rule : fml-rule (listof String) (String -> Index|#f) -> MapRule   `scope`: the names bound
;; where the rule stands
(define (lower-rule r scope index-of-name)
  (define implicit? (and (= 1 (length (fml-rule-sources r))) (= 1 (length (fml-rule-targets r)))
                         (null? (fml-rule-dependents r)) (null? (fml-rule-nested r))
                         (not (fml-target-variable (car (fml-rule-targets r))))))
  (define-values (sources after-sources)
    (for/fold ([acc '()] [sc scope] #:result (values (reverse acc) sc)) ([s (in-list (fml-rule-sources r))])
      (values (cons (lower-source s sc) acc)
              (if (fml-source-variable s) (cons (fml-source-variable s) sc) sc))))
  (define-values (targets after-targets)
    (for/fold ([acc '()] [sc after-sources] #:result (values (reverse acc) sc)) ([t (in-list (fml-rule-targets r))])
      (values (cons (lower-target t sc) acc)
              (if (fml-target-variable t) (cons (fml-target-variable t) sc) sc))))
  (map-rule (or (fml-rule-name r) (and (pair? (fml-rule-sources r)) (rule-label r)) "")
            sources targets
            (for/list ([call (in-list (fml-rule-dependents r))])
              (map-call (fml-call-name call) (index-of-name (fml-call-name call))
                        (for/list ([a (in-list (fml-call-args call))]) (lower-arg a after-targets))
                        call))
            (for/list ([n (in-list (fml-rule-nested r))]) (lower-rule n after-targets index-of-name))
            implicit? r (ir-loc-of r)))

;; ref : String (listof String) -> Ref
(define (ref name scope) (map-ref-name name (and (member name scope) #t)))

;; lower-source : fml-source (listof String) -> MapSource   a `where`, `check` and `log` see the
;; source's own variable; its `default` does not
(define (lower-source s scope)
  (define own (if (fml-source-variable s) (cons (fml-source-variable s) scope) scope))
  (define (site-in sc x) (and x (lower-site x sc)))
  (map-source (ref (fml-source-context s) scope) (fml-source-element s) (fml-source-type s)
              (fml-source-min s) (fml-source-max s)
              (site-in scope (fml-source-default s)) (fml-source-list-mode s) (fml-source-variable s)
              (site-in own (fml-source-where s)) (site-in own (fml-source-check s)) (site-in own (fml-source-log-expr s))
              s))

;; lower-target : fml-target (listof String) -> MapTarget
(define (lower-target t scope)
  (define element (fml-target-element t))
  (define transform
    (match (fml-target-transform t)
      [#f #f]
      [(fml-invoke "evaluate" (list (? string? var) (fml-fhirpath ast)))
       #:when (not (fml-target-context t))
       (map-evaluate (ref var scope) (lower-site (fml-fhirpath ast) scope))]
      [(fml-invoke name args) (map-op (string->symbol (string-append "fml." name))
                                      (for/list ([a (in-list args)]) (lower-arg a scope)))]
      [(fml-var name) (map-ref (ref name scope))]
      [other (lower-arg other scope)]))
  (map-target (and (fml-target-context t) (ref (fml-target-context t) scope))
              (and element (fml-target-context t) (path-steps element))
              transform (fml-target-variable t)
              (match (fml-target-share t)
                [#f #f]
                [(? string? id) (cons 'id id)]
                [_ (cons 'element (string-append (or (fml-target-context t) "") "." (or element "")))])
              t))

;; lower-arg : an Arg of the FML AST (a name, (fml-literal v), (fml-fhirpath ast)) -> Arg
(define (lower-arg a scope)
  (match a
    [(? string? name) (map-ref (ref name scope))]
    [(fml-literal v) (map-lit v)]
    [(fml-fhirpath _) (map-eval (lower-site a scope))]
    [(fml-var name) (map-ref (ref name scope))]))

;; lower-site : fml-fhirpath (listof String) -> Site   the heads bound where it stands made
;; externals (as the engine rewrites them when they hold a source value), lowered by FHIRPath
(define (lower-site fp scope)
  (define ast (fml-fhirpath-ast fp))
  (define heads (remove-duplicates (free-names ast)))
  (define names (remove-duplicates (append heads (extern-names ast))))
  (define bound (for/hash ([n (in-list heads)] #:when (member n scope)) (values n #t)))
  ;; the names it can read from the scope: those bound where it stands (a name bound nowhere here is
  ;; bound nowhere when it runs: FML's scopes are lexical)
  (map-site (lowered (rewrite-vars ast bound) #f '()) (filter (lambda (n) (member n scope)) names) fp))

;; ---- positions ------------------------------------------------------------------------------
;; ir-loc-of : node -> Loc   the node's place, as the IR says one (#f when it has none, or one the
;; IR cannot say: a source that is a path, a part missing)
(define (ir-loc-of node)
  (define l (attached-loc node))
  (and (loc? l)
       (let ([src (loc-source l)])
         (and (or (not src) (string? src) (symbol? src))
              (exact-positive-integer? (loc-line l)) (exact-positive-integer? (loc-column l))
              (exact-positive-integer? (loc-position l)) (exact-nonnegative-integer? (loc-span l))
              (ir-loc src (loc-line l) (loc-column l) (loc-position l) (loc-span l))))))
;; loc-of-ir : Loc node -> diagnostic Loc   where an error about the node is said: the IR's Loc,
;; else the node's own place, else nowhere (what the engine's run-error does)
(define (loc-of-ir l node)
  (if (ir-loc? l)
      (loc (ir-loc-source l) (ir-loc-line l) (ir-loc-column l) (ir-loc-position l) (ir-loc-span l))
      (or (attached-loc node) (loc #f #f #f #f #f))))

(module+ test
  (require rackunit (only-in fhir/r5/schemas) (only-in fml/parser/parse parse-fml) (only-in fhir/result/result ok-value))
  (define m (ok-value (parse-fml #<<EOF
map "http://x" = "t"
uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QR as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" alias Patient as target
let k = 'female';
group entry(source src : QR, target tgt : Patient) {
  src.item as item where (linkId = 'sex') -> tgt.gender = (item.answer.value) "sex";
  src.id -> tgt.id;
  src.item as i -> tgt.name as n share nm then nm(i, n);
  src -> tgt.active = evaluate(src, true);
}
group nm(source i, target n) { i.text as t -> n.text = t; }
EOF
)))
  (define maps (map-imports m))
  (define c (ctx m (uses-types m) maps (constant-values maps)))
  (define body (lower-map m c))
  (check-equal? (verify-map body) '())
  (define g0 (car (map-body-groups body)))
  (check-equal? (map map-group-name (map-body-groups body)) '("entry" "nm"))
  (check-equal? (map-param-type (car (map-group-params g0))) 'QuestionnaireResponse)
  (define rules (map-group-rules g0))
  (check-equal? (map map-rule-label rules) '("sex" "src.id" "src.item" "src"))
  (check-equal? (map map-rule-implicit? rules) '(#t #t #f #t))
  ;; the where sees `item`, made an external; `linkId` stays an element
  (define w (map-source-where (car (map-rule-sources (car rules)))))
  (check-equal? (map-site-heads w) '())
  (check-true (expr-program? (map-site-program w)))
  (check-equal? (map-call-group (car (map-rule-calls (caddr rules)))) 1)
  (check-equal? (map-target-share (car (map-rule-targets (caddr rules)))) '(id . "nm"))
  (check-equal? (map-target-steps (car (map-rule-targets (car rules)))) '("gender"))
  (check-match (map-target-transform (car (map-rule-targets (cadddr rules)))) (map-op 'fml.evaluate (list (map-ref (map-ref-name "src" #t)) _)))
  (check-equal? (map map-constant-name (map-body-constants body)) '("k"))
  ;; a rule's place, as the parser attached it
  (check-match (map-rule-loc (car rules)) (ir-loc #f 6 _ _ _)))
