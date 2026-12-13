#lang racket/base

;;; ir/tree.rkt — the map-program's reference back end: a match per form, at every run, as the
;;; engine (transform.rkt) walks its AST, with the target built in place (ir/runtime.rkt) and every
;;; FHIRPath site run by FHIRPath's IR tree walker (`ir-tree`). It is the definition the staged back
;;; end (ir/closure.rkt) is held to, and is itself held to the engine (tests/ir-harness.rkt).
;;;
;;; A Run is (run body ctx index-of evaluator): the program, the engine's context for this run (the
;;; map, its types, the maps whose groups it calls, the constants' values), the index of each group
;;; by its origin node (what a `types` group found by the engine's search is here), and the
;;; evaluator FHIRPath's sites run on.

(require racket/match racket/list racket/string
         fml/parser/ast
         (submod fml/transform internal)
         (only-in fml/transform current-fml-log current-empty-targets empty-value empty-where)
         fhir/ir/map
         (only-in fhir/model/node fhir?) (only-in fhirpath/print fhirpath->string)
         "runtime.rkt")

(provide (struct-out run) tree-run-group)

(struct run (body ctx index-of evaluator))

;; tree-run-group : Run Index Scope -> Void   the group's parent first (when the program has it),
;; then its rules
(define (tree-run-group rn i sc)
  (define g (list-ref (map-body-groups (run-body rn)) i))
  (when (map-group-extends g) (tree-run-group rn (map-group-extends g) sc))
  (for ([r (in-list (map-group-rules g))]) (run-rule rn r sc)))

(define (cache rn s) (site-cache s (run-evaluator rn)))

;; run-rule : Run MapRule Scope -> Void   every combination of the sources' matches, then the body
(define (run-rule rn r sc)
  (let loop ([ss (map-rule-sources r)] [sc sc])
    (cond
      [(null? ss) (run-rule-body rn r sc)]
      [else
       (define s (car ss))
       (for ([elem (in-list (source-matches rn r s sc))])
         (define sc1 (bind (if (map-source-variable s) (bind sc (map-source-variable s) elem) sc) source-key elem))
         (when (map-source-log s)
           ((current-fml-log) (string-join (for/list ([i (in-list (site-items (cache rn (map-source-log s)) elem sc1))])
                                             (format "~a" (item->jsexpr i)))
                                           " ")))
         (loop (cdr ss) sc1))])))

;; targets* : MapRule -> (listof fml-target)   the targets' origins, the nested rules' too
(define (targets* r)
  (append (map map-target-origin (map-rule-targets r)) (append-map targets* (map-rule-nested r))))

;; source-matches : Run MapRule MapSource Scope -> (listof value)   the source's values, counted;
;; of its type; its default when there are none; those its `where` holds for (a `where` that held
;; for none recorded at every target the rule would have written); each held to its `check`; in its
;; list mode
(define (source-matches rn r s sc)
  (define present (source-values r s sc))
  (check-cardinality r s (length present))
  (define typed (if (map-source-type s) (filter (lambda (e) (of-type? (run-ctx rn) e (map-source-type s))) present) present))
  (define base
    (if (and (null? typed) (map-source-default s))
        (let ([items (site-items (cache rn (map-source-default s)) #f sc)]) (if (pair? items) (list (car items)) '()))
        typed))
  (define (with-candidate e) (if (map-source-variable s) (bind sc (map-source-variable s) e) sc))
  (define where (map-source-where s))
  (define held (if where (filter (lambda (e) (site-true? (cache rn where) e (with-candidate e))) base) base))
  (when (and where (pair? base) (null? held) (current-empty-targets))
    (define reason (empty-where (map-site-origin where) (length base)
                                (for/list ([b (in-list base)] #:when (fhir? b)) (value->jsexpr b))
                                (map-rule-origin r)))
    (define h (current-empty-targets))
    (for ([t (in-list (targets* r))]) (hash-set! h t reason)))
  (define check (map-source-check s))
  (when check
    (for ([e (in-list held)])
      (unless (site-true? (cache rn check) e (bind (with-candidate e) source-key e))
        (rule-fail r "check condition failed: ~a"
                   (fhirpath->string (fml-fhirpath-ast (map-site-origin check)))))))
  (in-mode r s held))

;; run-rule-body : Run MapRule Scope -> Void
(define (run-rule-body rn r sc)
  (define sc2 (for/fold ([sc sc]) ([t (in-list (map-rule-targets r))]) (run-target rn r t sc)))
  (for ([call (in-list (map-rule-calls r))]) (run-call rn call sc2 r))
  (for ([nr (in-list (map-rule-nested r))]) (run-rule rn nr sc2)))

;; origin-transform : MapTarget -> the engine's transform node of the target
(define (origin-transform t) (fml-target-transform (map-target-origin t)))

;; transform-value* : Run MapRule MapTarget Transform Scope slot|#f -> JSON
(define (transform-value* rn r t tr sc slot)
  (match tr
    [(map-lit v) v]
    [(map-eval s) (site-scalar (cache rn s) #f sc)]
    [(map-ref (map-ref-name name _)) (value->jsexpr (lookup sc name))]
    [(map-op op _)
     (define name (substring (symbol->string op) 4))
     ((transform-run (transform-ref (map-rule-origin r) name)) (run-ctx rn) (map-rule-origin r)
                                                              (fml-invoke-args (origin-transform t)) sc slot)]))

;; run-target : Run MapRule MapTarget Scope -> Scope
(define (run-target rn r t sc)
  (cond
    [(map-target-context t) (run-element-target rn r t sc)]
    [else
     (define v (match (map-target-transform t)
                 [(map-evaluate (map-ref-name var _) site)
                  (let ([items (site-items (cache rn site) (lookup sc var) sc)]) (if (pair? items) (car items) 'null))]
                                  ;; an object made on its own is a value being built (the engine's `standalone`)
                 [(and tr (map-op _ _))
                  (let ([v (transform-value* rn r t tr sc #f)])
                    (if (hash? v) (root-slot v (standalone-type (run-ctx rn) (origin-transform t) sc)) v))]
                 [tr (transform-value* rn r t tr sc #f)]))
     (if (map-target-variable t) (bind sc (map-target-variable t) v) sc)]))

;; run-element-target : Run MapRule MapTarget Scope -> Scope   the element made (or shared), and
;; written: a `types` group's run, the transform's value, or the source value carried over
(define (run-element-target rn r t sc)
  (define c (run-ctx rn))
  (define ro (map-rule-origin r)) (define to (map-target-origin t))
  (define name (map-ref-name-name (map-target-context t)))
  (define context (lookup sc name))
  (unless (tslot? context) (rule-fail r "target context ~a is not a target" name))
  (define tr (map-target-transform t))
  (define src-elem (lookup sc source-key))
  (define implicit? (map-rule-implicit? r))
  (define evaluated (match tr [(map-eval s) (site-items (cache rn s) #f sc)] [_ #f]))
  (define forced-type (cond [(pair? evaluated) (type-name-of (car evaluated))]
                            [tr (value-type (origin-transform t) sc)]
                            [(and implicit? src-elem) (type-name-of src-elem)]
                            [else #f]))
  (define steps (map-target-steps t))
  (define share (map-target-share t))
  (define slot
    (cond
      [(not steps) context]
      [(and share (hash-ref (scope-shares sc) share #f))]
      [else
       (define n (length steps))
       (define s (for/fold ([s context]) ([e (in-list steps)] [i (in-naturals)])
                   (child-slot! s e (and (= i (sub1 n)) forced-type))))
       (when share (hash-set! (scope-shares sc) share s))
       s]))
  (define typed-source (match tr [(map-ref (map-ref-name n _)) (lookup sc n)] [#f (and implicit? steps src-elem)] [_ #f]))
  (define group (types-group-index c (run-index-of rn) typed-source slot (eq? slot context)))
  (cond
    [group (tree-run-group rn group (call-scope c (list-ref (map-body-groups (run-body rn)) group) (list typed-source slot) sc))]
    [tr (define v (match evaluated
                    [#f (transform-value* rn r t tr sc slot)]
                    ['() 'null]
                    [(cons first _) (item->jsexpr first)]))
        (check-primitive-target! ro to slot v (origin-transform t))
        (if (eq? v 'null)
            (let ([h (current-empty-targets)]) (when h (hash-set! h to (empty-value (and (fhir? src-elem) (value->jsexpr src-elem))))))
            ((tslot-set! slot) (coerce/checked ro to v (tslot-prim slot))))]
    [(and implicit? steps src-elem)
     ((tslot-set! slot) (coerce/checked ro to (value->jsexpr src-elem) (tslot-prim slot)))]
    [else (void)])
  (if (map-target-variable t) (bind sc (map-target-variable t) slot) sc))

;; run-call : Run MapCall Scope MapRule -> Void   `then group(a, b)`
(define (run-call rn call sc r)
  (define i (map-call-group call))
  (define groups (map-body-groups (run-body rn)))
  (unless i (rule-fail r "~a" (unknown-group-message (run-ctx rn) (map-call-name call))))
  (define g (list-ref groups i))
  (unless (= (length (map-call-args call)) (length (map-group-params g)))
    (rule-fail r "group ~a takes ~a parameters, called with ~a"
               (map-group-name g) (length (map-group-params g)) (length (map-call-args call))))
  (define args (for/list ([a (in-list (map-call-args call))]) (arg-of r (map-call-name call) a sc (lambda (s) (cache rn s)))))
  (tree-run-group rn i (call-scope (run-ctx rn) g args sc)))
