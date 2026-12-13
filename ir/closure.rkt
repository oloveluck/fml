#lang racket/base

;;; ir/closure.rkt — the map-program's staged back end: the tree walker's recursion (ir/tree.rkt)
;;; done once per program, each form answering a closure that does only the data's work.
;;; What a run of the tree finds again at every step is found here when the program is compiled: a
;;; group by its index (a vector of compiled groups), a FHIRPath site's cache (its heads, its ready
;;; forms), a transform's entry, the type a transform's value picks a choice element by when the
;;; transform says it, which `types` group answers an implicit copy of a type into a type (asked once
;;; per pair), a target's element path, a rule's targets all the way down, its label.
;;; THE ERROR RULE, as the IR states it: compiling never raises; what would fail fails when it runs,
;;; with the message the tree gives (an unknown transform, a call of no group).
;;; A Compiled group is (Ctx Scope -> Void); a run's Ctx is the engine's (its constants are the run's).

(require racket/match racket/list racket/string
         fml/parser/ast
         (submod fml/transform internal)
         (only-in fml/transform current-fml-log current-empty-targets empty-value empty-where)
         fhir/ir/map
         (only-in fhir/model/node fhir? fhir-type)
         (only-in fhirpath/print fhirpath->string)
         (only-in fhirpath/ir/optimize current-ir-passes)
         "runtime.rkt")

(provide closure-compile)

;; closure-compile : MapBody (hasheq fml-group -> Index) [evaluator] -> (Ctx Scope -> Void)   the
;; entry group's compiled run
(define (closure-compile body index-of [evaluator 'default])
  (define groups (list->vector (map-body-groups body)))
  (define compiled (make-vector (vector-length groups) #f))
  (define (group-run i) (lambda (c sc) ((vector-ref compiled i) c sc)))
  (define k (cx groups group-run index-of evaluator (make-hash)))
  (for ([g (in-vector groups)] [i (in-naturals)]) (vector-set! compiled i (compile-group k g)))
  (vector-ref compiled 0))

;; A Cx is (cx groups group-run index-of evaluator types-groups): what compiling a program knows —
;; the groups, a procedure to a group's compiled run by index (filled when every group is compiled),
;; the groups by origin, the FHIRPath evaluator, and the `types` group of each pair of types met
;; (asked once a program: the groups and the types do not change while it is held)
(struct cx (groups group-run index-of evaluator types-groups))

(define (cache cx s) (site-cache s (cx-evaluator cx)))

;; compile-group : Cx MapGroup -> Compiled
(define (compile-group cx g)
  (define parent (and (map-group-extends g) ((cx-group-run cx) (map-group-extends g))))
  (define rules (map (lambda (r) (compile-rule cx r)) (map-group-rules g)))
  (lambda (c sc)
    (when parent (parent c sc))
    (for ([run (in-list rules)]) (run c sc))))

;; targets* : MapRule -> (listof fml-target)
(define (targets* r)
  (append (map map-target-origin (map-rule-targets r)) (append-map targets* (map-rule-nested r))))

;; compile-rule : Cx MapRule -> Compiled   the sources as nested loops, then the body
(define (compile-rule cx r)
  (define body (compile-rule-body cx r))
  (for/foldr ([next body]) ([s (in-list (map-rule-sources r))])
    (compile-source cx r s next)))

;; compile-source : Cx MapRule MapSource Compiled -> Compiled   for each value the source selects,
;; its variable bound, its log said, then `next`
(define (compile-source cx r s next)
  (define matches (compile-matches cx r s))
  (define variable (map-source-variable s))
  (define log (and (map-source-log s) (cache cx (map-source-log s))))
  (lambda (c sc)
    (for ([elem (in-list (matches c sc))])
      (define sc1 (bind (if variable (bind sc variable elem) sc) source-key elem))
      (when log
        ((current-fml-log) (string-join (for/list ([i (in-list (site-items log elem sc1))]) (format "~a" (item->jsexpr i))) " ")))
      (next c sc1))))

;; compile-matches : Cx MapRule MapSource -> (Ctx Scope -> (listof value))   ir/tree's source-matches
(define (compile-matches cx r s)
  (define type (map-source-type s))
  (define default (and (map-source-default s) (cache cx (map-source-default s))))
  (define variable (map-source-variable s))
  (define where (and (map-source-where s) (cache cx (map-source-where s))))
  (define where-origin (and where (map-site-origin (map-source-where s))))
  (define where-reads-variable? (and where variable (member variable (map-site-heads (map-source-where s))) #t))
  (define check (and (map-source-check s) (cache cx (map-source-check s))))
  (define check-text (and check (fhirpath->string (fml-fhirpath-ast (map-site-origin (map-source-check s))))))
  (define all-targets (targets* r))
  (define ro (map-rule-origin r))
  (define counted? (or (map-source-min s) (map-source-max s)))
  (define moded? (map-source-mode s))
  (lambda (c sc)
    (define present (source-values r s sc))
    (when counted? (check-cardinality r s (length present)))
    (define typed (if type (filter (lambda (e) (of-type? c e type)) present) present))
    (define base
      (if (and default (null? typed))
          (let ([items (site-items default #f sc)]) (if (pair? items) (list (car items)) '()))
          typed))
    (define (with-candidate e) (if variable (bind sc variable e) sc))
    ;; a `where` that does not read the variable is given the scope without it (a site reads from the
    ;; scope only the names it says: its heads)
    (define held (cond [(not where) base]
                       [where-reads-variable? (filter (lambda (e) (site-true? where e (with-candidate e))) base)]
                       [else (filter (lambda (e) (site-true? where e sc)) base)]))
    (when (and where (pair? base) (null? held) (current-empty-targets))
      (define reason (empty-where where-origin (length base)
                                  (for/list ([b (in-list base)] #:when (fhir? b)) (value->jsexpr b))
                                  ro))
      (define h (current-empty-targets))
      (for ([t (in-list all-targets)]) (hash-set! h t reason)))
    (when check
      (for ([e (in-list held)])
        (unless (site-true? check e (bind (with-candidate e) source-key e))
          (rule-fail r "check condition failed: ~a" check-text))))
    (if moded? (in-mode r s held) held)))

;; compile-rule-body : Cx MapRule -> Compiled   the targets in order, the calls, the nested rules
(define (compile-rule-body cx r)
  (define targets (map (lambda (t) (compile-target cx r t)) (map-rule-targets r)))
  (define calls (map (lambda (call) (compile-call cx r call)) (map-rule-calls r)))
  (define nested (map (lambda (n) (compile-rule cx n)) (map-rule-nested r)))
  (lambda (c sc)
    (define sc2 (for/fold ([sc sc]) ([t (in-list targets)]) (t c sc)))
    (for ([call (in-list calls)]) (call c sc2))
    (for ([n (in-list nested)]) (n c sc2))))

;; compile-transform : Cx MapRule MapTarget Transform -> (Ctx Scope slot|#f -> JSON)
(define (compile-transform cx r t tr)
  (define ro (map-rule-origin r))
  (match tr
    [(map-lit v) (lambda (c sc slot) v)]
    [(map-eval s) (let ([sc* (cache cx s)]) (lambda (c sc slot) (site-scalar sc* #f sc)))]
    [(map-ref (map-ref-name name _)) (lambda (c sc slot) (value->jsexpr (lookup sc name)))]
    [(map-op op _)
     (define name (substring (symbol->string op) 4))
     (define args (fml-invoke-args (fml-target-transform (map-target-origin t))))
     ;; an unknown transform is the rule's error when the target runs, not when it is compiled
     (define entry (with-handlers ([exn:fail? (lambda (_) #f)]) (transform-ref ro name)))
     (if entry
         (let ([run (transform-run entry)]) (lambda (c sc slot) (run c ro args sc slot)))
         (lambda (c sc slot) ((transform-run (transform-ref ro name)) c ro args sc slot)))]))

;; compile-target : Cx MapRule MapTarget -> (Ctx Scope -> Scope)
(define (compile-target cx r t)
  (define variable (map-target-variable t))
  (cond
    [(map-target-context t)
     (define run (compile-element-target cx r t))
     (lambda (c sc) (let ([slot (run c sc)]) (if variable (bind sc variable slot) sc)))]
    [else
     (define value
       (match (map-target-transform t)
         [(map-evaluate (map-ref-name var _) site)
          (let ([sc* (cache cx site)])
            (lambda (c sc) (let ([items (site-items sc* (lookup sc var) sc)]) (if (pair? items) (car items) 'null))))]
                  [(and tr (map-op _ _))
          (let ([f (compile-transform cx r t tr)]
                [origin (fml-target-transform (map-target-origin t))])
            (lambda (c sc) (let ([v (f c sc #f)]) (if (hash? v) (root-slot v (standalone-type c origin sc)) v))))]
         [tr (let ([f (compile-transform cx r t tr)]) (lambda (c sc) (f c sc #f)))]))
     (lambda (c sc) (let ([v (value c sc)]) (if variable (bind sc variable v) sc)))]))

;; static-forced-type : MapTarget -> (or/c 'dynamic String #f)   the type a transform's value picks a
;; choice element by, when the transform alone says it (the engine's `value-type`, which reads a
;; transform's literal arguments, not the scope); 'dynamic for a variable's value
(define (static-forced-type t)
  (match (map-target-transform t)
    [(map-ref _) 'dynamic]
    [(map-op _ _) (value-type (fml-target-transform (map-target-origin t)) #f)]
    [_ #f]))

;; compile-element-target : Cx MapRule MapTarget -> (Ctx Scope -> slot)   ir/tree's
;; run-element-target, answering the slot made (or the context)
(define (compile-element-target cx r t)
  (define ro (map-rule-origin r)) (define to (map-target-origin t))
  (define origin-tr (fml-target-transform to))
  (define name (map-ref-name-name (map-target-context t)))
  (define tr (map-target-transform t))
  (define implicit? (map-rule-implicit? r))
  (define eval-site (match tr [(map-eval s) (cache cx s)] [_ #f]))
  (define static-type (static-forced-type t))
  (define steps (map-target-steps t))
  (define n (if steps (length steps) 0))
  (define ics (if steps (for/list ([_ (in-list steps)]) (make-inline-cache)) '()))
  (define share (map-target-share t))
  (define typed-name (match tr [(map-ref (map-ref-name v _)) v] [_ #f]))
  (define value (and tr (compile-transform cx r t tr)))
  (define groups (cx-groups cx))
  (define types-groups (cx-types-groups cx))
  (define index-of (cx-index-of cx))
  ;; group-for : Ctx value slot -> Index | #f   asked once per pair of types
  (define (group-for c typed-source slot context)
    (define key (cond [(and (fhir? typed-source) (tslot-type slot)) (vector (fhir-type typed-source) (tslot-type slot))]
                      [(and typed-source (not (fhir? typed-source)) (tslot-prim slot) (not (eq? slot context)) (type-name-of typed-source))
                       => (lambda (st) (vector st (tslot-prim slot)))]
                      [else #f]))
    (and key (hash-ref! types-groups key (lambda () (types-group-index c index-of typed-source slot (eq? slot context))))))
  (lambda (c sc)
    (define context (lookup sc name))
    (unless (tslot? context) (rule-fail r "target context ~a is not a target" name))
    (define src-elem (lookup sc source-key))
    (define evaluated (and eval-site (site-items eval-site #f sc)))
    (define forced-type (cond [(pair? evaluated) (type-name-of (car evaluated))]
                              [(eq? static-type 'dynamic) (variable-type-name (lookup sc typed-name))]
                              [tr static-type]
                              [(and implicit? src-elem) (type-name-of src-elem)]
                              [else #f]))
    (define slot
      (cond
        [(not steps) context]
        [(and share (hash-ref (scope-shares sc) share #f))]
        [else
         (define s (for/fold ([s context]) ([e (in-list steps)] [ic (in-list ics)] [i (in-naturals)])
                     (child-slot! s e (and (= i (sub1 n)) forced-type) ic)))
         (when share (hash-set! (scope-shares sc) share s))
         s]))
    (define typed-source (cond [typed-name (lookup sc typed-name)] [tr #f] [else (and implicit? steps src-elem)]))
    (define group (group-for c typed-source slot context))
    (cond
      [group (((cx-group-run cx) group) c (call-scope c (vector-ref groups group) (list typed-source slot) sc))]
      [tr (define v (match evaluated
                      [#f (value c sc slot)]
                      ['() 'null]
                      [(cons first _) (item->jsexpr first)]))
          (check-primitive-target! ro to slot v origin-tr)
          (if (eq? v 'null)
              (let ([h (current-empty-targets)]) (when h (hash-set! h to (empty-value (and (fhir? src-elem) (value->jsexpr src-elem))))))
              ((tslot-set! slot) (coerce/checked ro to v (tslot-prim slot))))]
      [(and implicit? steps src-elem)
       ((tslot-set! slot) (coerce/checked ro to (value->jsexpr src-elem) (tslot-prim slot)))]
      [else (void)])
    slot))

;; compile-call : Cx MapRule MapCall -> Compiled   `then group(a, b)`: a call of no group, or with
;; another number of arguments, is the rule's error when it runs
(define (compile-call cx r call)
  (define i (map-call-group call))
  (define callee (map-call-name call))
  (define args (map-call-args call))
  (define caches (for/list ([a (in-list args)]) (match a [(map-eval s) (cache cx s)] [_ #f])))
  (define (arg-values sc)
    (for/list ([a (in-list args)] [sc* (in-list caches)])
      (if sc* (site-scalar sc* #f sc) (arg-of r callee a sc #f))))
  (cond
    [(not i) (lambda (c sc) (rule-fail r "~a" (unknown-group-message c callee)))]
    [else
     (define g (vector-ref (cx-groups cx) i))
     (define arity (length (map-group-params g)))
     (define run ((cx-group-run cx) i))
     (if (= (length args) arity)
         (lambda (c sc) (run c (call-scope c g (arg-values sc) sc)))
         (lambda (c sc) (rule-fail r "group ~a takes ~a parameters, called with ~a" (map-group-name g) arity (length args))))]))
