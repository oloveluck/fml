#lang racket/base

;;; ir.rkt — a map run through the Core IR (fhir/ir; docs/core-ir.md phase 4).
;;;
;;; transform.rkt's `run-map` comes here once a map's runs by its own engine have visited a thousand
;;; rules (`current-map-engine` 'tiered, the default), or from a map's first run (FML_ENGINE=ir).
;;; A map is PREPARED once (`prepared-of`): its imports resolved and its `uses` registered as the
;;; engine does at every run, lowered to a map-program (ir/lower.rkt), verified (fhir/ir/map's
;;; `verify-map`, each FHIRPath site with FHIRPath's own verifier), and compiled by the back end in
;;; force; a later run of the same map reuses it for as long as what the preparation read is what it
;;; was — the type registry, the resources modules registered (fhir/registry), the maps registered
;;; here, the data source and the packages (each compared by identity or generation). Every run then
;;; does what the engine does after its prologue: the constants' values, the source's type checked,
;;; the target made, the entry group run, the result finalized.
;;; Which back end:
;;;   current-map-arm   'closure (default) | 'tree         FML_IR=tree|closure
;;                     ('tree/default: the tree with its sites on FHIRPath's evaluator in force, for
;;                     measuring what staging alone buys)
;;; FHIRPath's sites run on FHIRPath's IR: the tree arm on `ir-tree`, the closure arm on the
;;; evaluator FHIRPath has in force (ir-closure with its passes: FHIRPATH_IR_PASSES), as the engine.

(require racket/contract racket/match racket/list
         fml/parser/ast
         (submod fml/transform internal)
         (only-in fml/transform uses-types url-leaf)
         fhir/ir/ast fhir/ir/map
         (only-in fhir/ir/check verify problem-where problem-message)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in fhirpath/ir/catalogue fhirpath-dialect)
         (only-in fhir/model/node fhir?)
         (only-in fhir/model/registry type-registry-generation type-registered?)
         (only-in fhir/sd/logical resolve-structure-definition/data)
         (only-in fhir/registry registry-generation)
         (only-in fhir/data-source current-data-source)
         (only-in fhir/sd/sd-index current-sd-packages)
         (only-in fhirpath/ir/optimize current-ir-passes)
         "ir/lower.rkt" "ir/runtime.rkt" "ir/tree.rkt" "ir/closure.rkt")

(provide (contract-out
          [ir-run-map     (-> fml-map? fhir? any/c)]  ; (what it answers is held by transform.rkt's run-map, as the engine's is)
          [map-program-of (-> fml-map? map-program?)]
          [map-problems   (-> map-program? list?)]
          [current-map-arm (parameter/c (or/c 'tree 'closure 'tree/default))]))

;; current-map-arm : the back end a map runs on through the IR
(define current-map-arm (make-parameter (if (equal? (getenv "FML_IR") "tree") 'tree 'closure)))

;; map-problems : MapProgram -> (listof Problem)   everything the verifier asks of a map's program:
;; its shape and scopes (verify-map), each site's FHIRPath program addressed, in FHIRPath's dialect,
;; its steps held to the types they name
(define (map-problems p)
  (verify-map (map-program-groups p)
              #:verify-site (lambda (q) (verify q #:addressed? #t #:dialect fhirpath-dialect #:step-check fhir-step-problem))))

;; A Prepared is (prepared key maps types program index-of compiled): what a map's run reads that
;; depends on the map and its world alone. key: what the preparation read (a Key); compiled: the
;; back ends' entries made so far ((cons arm FHIRPath-passes) -> Entry).
;; A Key is (vector type-generation imports resolved):
;;   imports  : #f when no map has imports, else (vector registry-generation registrations
;;              data-source packages): what resolving an import reads
;;   resolved : (listof (cons url StructureDefinition|#f)) each `uses` no registered type answered,
;;              and the definition it resolved to (the engine resolves it again at every run: the
;;              data source, the resources modules registered, the packages)
;; A run of the same map reuses the preparation while the type registry is what it was, the
;; imports would resolve as they did, and each such `uses` resolves to an equal definition.
;; An Entry is (Ctx Scope -> Void): the entry group run in a scope.
(struct prepared (key maps types program index-of compiled))
(define preparations (make-ephemeron-hasheq))

;; imports-key : -> (vector …)
(define (imports-key) (vector (registry-generation) (fml-registrations) (current-data-source) (current-sd-packages)))
(define (same-imports? a b)
  (and (eqv? (vector-ref a 0) (vector-ref b 0)) (eqv? (vector-ref a 1) (vector-ref b 1))
       (eq? (vector-ref a 2) (vector-ref b 2)) (eq? (vector-ref a 3) (vector-ref b 3))))
;; same-world? : Key -> Boolean
(define (same-world? key)
  (and (eqv? (vector-ref key 0) (type-registry-generation))
       (let ([i (vector-ref key 1)]) (or (not i) (same-imports? i (imports-key))))
       (for/and ([u (in-list (vector-ref key 2))])
         (equal? (resolve-structure-definition/data (car u)) (cdr u)))))

;; unregistered-uses : (listof fml-map) -> (listof url)   the `uses` whose type no registered type
;; answers by its name (the engine resolves them at every run)
(define (unregistered-uses maps)
  (for*/list ([im (in-list maps)] [use (in-list (fml-map-uses im))]
              #:unless (type-registered? (string->symbol (url-leaf (fml-use-url use)))))
    (fml-use-url use)))

;; prepared-of : fml-map -> Prepared   the map's imports and types as the engine resolves them at
;; every run (`map-imports`, each map's `uses` registered, the map's own names winning), lowered and
;; verified — once for as long as the world it read is what it was
(define (prepared-of m)
  (define p (hash-ref preparations m #f))
  (cond
    [(and p (same-world? (prepared-key p))) p]
    [else
     (define maps (map-imports m))
     (define resolved (for/list ([url (in-list (unregistered-uses maps))]) (cons url (resolve-structure-definition/data url))))
     (define types (for/fold ([h (hash)]) ([im (in-list (reverse maps))])
                     (for/fold ([h h]) ([(k v) (in-hash (uses-types im))]) (hash-set h k v))))
     (define program (map-program (lower-map m (ctx m types maps (hash)))))
     (verified! m program)
     (define index-of (for/hasheq ([g (in-list (map-body-groups (map-program-groups program)))] [i (in-naturals)])
                        (values (map-group-origin g) i)))
     (define key (vector (type-registry-generation)
                         (and (for/or ([im (in-list maps)]) (pair? (fml-map-imports im))) (imports-key))
                         resolved))
     (define q (prepared key maps types program index-of (make-hash)))
     (hash-set! preparations m q)
     q]))

;; verified! : fml-map MapProgram -> Void   a program that does not verify is a fault of the lowering,
;; never of the map: refused, naming the problems
(define (verified! m p)
  (define problems (map-problems p))
  (unless (null? problems)
    (error 'fml "the Core IR made a map-program for ~a that does not verify: ~a" (fml-map-url m)
           (for/list ([pr (in-list problems)]) (format "~s: ~a" (problem-where pr) (problem-message pr))))))

;; map-program-of : fml-map -> MapProgram   the map's program in the world in force
(define (map-program-of m) (prepared-program (prepared-of m)))

;; entry-of : Prepared Symbol -> Entry   the back end's entry, made once
(define (entry-of p arm)
  (define key (cons arm (current-ir-passes)))
  (or (hash-ref (prepared-compiled p) key #f)
      (let ([e (case arm
                 [(tree) (lambda (c sc) (tree-run-group (run (map-program-groups (prepared-program p)) c (prepared-index-of p) 'ir-tree) 0 sc))]
                 [(tree/default) (lambda (c sc) (tree-run-group (run (map-program-groups (prepared-program p)) c (prepared-index-of p) 'default) 0 sc))]
                 [else (closure-compile (map-program-groups (prepared-program p)) (prepared-index-of p) 'default)])])
        (hash-set! (prepared-compiled p) key e)
        e)))

;; ir-run-map : fml-map node -> JSON   what transform.rkt's `run-map` answers
(define (ir-run-map m src)
  (define p (prepared-of m))
  (define maps (prepared-maps p))
  (define c (ctx m (prepared-types p) maps (constant-values maps)))
  (define entry (car (fml-map-groups m)))
  (check-source-type! c entry src)
  (define target-sym (target-type-of c entry))
  (define root (root-slot (hash 'resourceType (symbol->string target-sym)) target-sym))
  (define sc (scope (for/fold ([vars (ctx-constants c)]) ([(k v) (in-hash (bind-params entry src root))]) (hash-set vars k v))
                    (make-hash)))
  ((entry-of p (current-map-arm)) c sc)
  (slot-final root))
