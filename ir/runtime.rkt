#lang racket/base

;;; ir/runtime.rkt — what the map-program back ends (ir/tree.rkt, ir/closure.rkt) share: the target
;;; being BUILT, by mutation; a FHIRPath site evaluated as the engine evaluates an expression; the
;;; parts of a rule's run that read no program structure (a source's values, its list mode, its
;;; cardinality, a call's arguments); and where an error is said.
;;;
;;; THE TARGET. The engine (transform.rkt) builds the target as an immutable JSON value through a
;;; chain of closures: every write rebuilds each enclosing object, and appending to a list copies
;;; it, so a target with n entries in a list costs n². Here a target is built in place (the research
;;; survey's rule for FML: "build targets by mutation"), and reads as exactly the value the engine's
;;; would hold at every moment — the law the harness checks:
;;;   A TValue (what a place in the target holds) is one of:
;;;     a JSON value, immutable           as a transform, a copy or a literal made it
;;;     (tnode kind table)                an object being built: table a mutable hasheq from key to
;;;                                       TValue; kind 'equal | 'eq | 'eqv, the kind of immutable
;;;                                       hash it reads as (a transform may have made a hasheq)
;;;     (tlist items count)               a list being built: items a vector of TValue, count used
;;;   A Place (where a slot writes) is one of:
;;;     (place-root box)                  the target resource
;;;     (place-field parent key)          an element that does not repeat, of the parent slot's value
;;;     (place-entry parent key index)    the index-th entry of a repeating element
;;; A slot (`mslot`) is the engine's `tslot` — its type and primitive code, `get` (the value it
;;; reads as, immutable) and `set!` — with its Place, so the engine's transforms, which read and
;;; write slots, run unchanged.
;;; Reading a place follows the engine's own rules: a field of a value that is no object reads as an
;;; empty object, an object written into replaces a value that is none (`as-hash`), a repeating
;;; element's value that is no list is a list of it (`as-list`).

(require racket/match racket/list racket/string racket/lazy-require
         fml/parser/ast
         (submod fml/transform internal)
         fml/schema
         fhir/ir/map
         (only-in fhir/model/node fhir? fhir-type)
         (only-in (submod fhir/model/node unchecked) fhir-ref fhir-field-names)
         (only-in fhir/model/registry type-registry-generation)
         (only-in fhir/diagnostic diagnostic raise-diagnostic)
         (only-in fhirpath/eval fhirpath-procedure fhirpath-procedure/evaluator)
         (only-in fhirpath/value item->system)
         (only-in fhirpath/ir/optimize current-ir-passes)
         (only-in "lower.rkt" loc-of-ir))

(lazy-require [fhir/terminology/operations (current-terminology-resolver)]
              [fhir/terminology/service (make-terminology/resolver)])

(provide (struct-out tnode) (struct-out tlist) (struct-out mslot)
         root-slot materialize child-slot! slot-value-of slot-final make-inline-cache
         site-cache site-items site-true? site-scalar
         run-place rule-fail group-fail
         source-values check-cardinality in-mode source-label
         arg-of call-scope types-group-index unknown-group-message)

;; ---- the target ------------------------------------------------------------------------------
(struct tnode (kind table))
(struct tlist ([items #:mutable] [count #:mutable]))
(struct place-root (box))
(struct place-field (parent key))
(struct place-entry (parent key index))
(struct mslot tslot (place))

;; empty-object : -> the engine's (hash), what a field read where nothing is reads as
(define empty-object (hash))

;; place-value : Place -> TValue   what the place holds (raising as the engine's `list-ref` does
;; when an entry is gone: its parent was written over with a shorter list)
(define (place-value p)
  (match p
    [(place-root b) (unbox b)]
    [(place-field parent key)
     (define pv (place-value (mslot-place parent)))
     (cond [(tnode? pv) (hash-ref (tnode-table pv) key empty-object)]
           [(hash? pv) (hash-ref pv key empty-object)]
           [else empty-object])]
    [(place-entry parent key index)
     (define pv (place-value (mslot-place parent)))
     (define lv (cond [(tnode? pv) (hash-ref (tnode-table pv) key '())]
                      [(hash? pv) (hash-ref pv key '())]
                      [else '()]))
     (cond [(and (tlist? lv) (< index (tlist-count lv))) (vector-ref (tlist-items lv) index)]
           [else (list-ref (as-list (materialize lv)) index)])]))

;; store! : Place TValue -> Void   the place holds the value (the objects above it made objects)
(define (store! p v)
  (match p
    [(place-root b) (set-box! b v)]
    [(place-field parent key) (hash-set! (tnode-table (node-at! (mslot-place parent))) key v)]
    [(place-entry parent key index)
     (define l (list-at! (node-at! (mslot-place parent)) key))
     (if (< index (tlist-count l))
         (vector-set! (tlist-items l) index v)
         (list-set (tlist->list l) index v))]))            ; the engine's error, as it says it

;; node-at! : Place -> tnode   the object at the place, made one if it is not: an immutable object
;; becomes one being built (the same entries, the same kind), anything else an empty one
(define (node-at! p)
  (define v (place-value p))
  (cond [(tnode? v) v]
        [else (define n (if (hash? v) (hash->tnode v) (tnode 'equal (make-hasheq))))
              (store! p n)
              n]))
(define (hash->tnode h)
  (define t (make-hasheq))
  (for ([(k x) (in-hash h)]) (hash-set! t k x))
  (tnode (cond [(hash-eq? h) 'eq] [(hash-eqv? h) 'eqv] [else 'equal]) t))

;; list-at! : tnode Symbol -> tlist   the node's list at key, made one if it is not (`as-list`)
(define (list-at! n key)
  (define v (hash-ref (tnode-table n) key '()))
  (cond [(tlist? v) v]
        [else (define items (as-list v))
              (define l (tlist (list->vector items) (length items)))
              (hash-set! (tnode-table n) key l)
              l]))
(define (tlist->list l) (for/list ([i (in-range (tlist-count l))]) (vector-ref (tlist-items l) i)))
(define (tlist-push! l v)
  (define n (tlist-count l))
  (when (= n (vector-length (tlist-items l)))
    (define bigger (make-vector (max 4 (* 2 n)) #f))
    (vector-copy! bigger 0 (tlist-items l))
    (set-tlist-items! l bigger))
  (vector-set! (tlist-items l) n v)
  (set-tlist-count! l (add1 n)))

;; materialize : TValue -> JSON   the immutable value a place reads as
(define (materialize v)
  (cond [(tnode? v)
         (define pairs (for/list ([(k x) (in-hash (tnode-table v))]) (cons k (materialize x))))
         (case (tnode-kind v)
           [(eq) (make-immutable-hasheq pairs)]
           [(eqv) (make-immutable-hasheqv pairs)]
           [else (make-immutable-hash pairs)])]
        [(tlist? v) (for/list ([i (in-range (tlist-count v))]) (materialize (vector-ref (tlist-items v) i)))]
        [else v]))

;; final : TValue -> JSON   what the engine's `finalize` makes of the value it reads as (empty objects
;; and lists left out, every object an equal-based hash), in one pass
(define (final v)
  (cond [(tnode? v)
         (for/fold ([h (hash)]) ([(k x) (in-hash (tnode-table v))])
           (define fx (final x))
           (if (or (equal? fx (hash)) (equal? fx '())) h (hash-set h k fx)))]
        [(tlist? v)
         (for*/list ([i (in-range (tlist-count v))] [fx (in-value (final (vector-ref (tlist-items v) i)))]
                     #:unless (or (equal? fx (hash)) (equal? fx '())))
           fx)]
        [else (finalize v)]))
;; slot-final : mslot -> JSON   the target, finalized
(define (slot-final s) (final (place-value (mslot-place s))))

;; make-slot : Place type prim -> mslot
(define (make-slot p type prim)
  (mslot (lambda () (materialize (place-value p))) (lambda (v) (store! p v)) type prim p))

;; root-slot : JSON type -> mslot   the target resource, its initial value
(define (root-slot init type) (make-slot (place-root (box init)) type #f))
;; slot-value-of : mslot -> JSON
(define (slot-value-of s) ((tslot-get s)))

;; element-at : type|#f String type-name|#f -> Element   the element a slot of the type makes for the
;; name (the schema's, else an element the schema does not know: open), asked of the schema once per
;; (type, name, forced type) for as long as the type registry is what it was
(define elements (make-hash))
(define elements-generation -1)
(define (element-at type elem forced)
  (unless (eqv? elements-generation (type-registry-generation))
    (hash-clear! elements) (set! elements-generation (type-registry-generation)))
  (hash-ref! elements (vector type elem forced)
             (lambda () (or (element-of type elem forced) (element (string->symbol elem) #f (type-name->ty forced))))))

;; An InlineCache is a mutable vector #(generation type forced element): the element a step met
;; last (a staged target's step keeps one: the parent's type rarely changes from run to run).
;; make-inline-cache : -> InlineCache
(define (make-inline-cache) (vector -1 #f #f #f))
;; element-at/ic : InlineCache type String type-name|#f -> Element
(define (element-at/ic ic type elem forced)
  (define g (type-registry-generation))
  (if (and (eqv? (vector-ref ic 0) g) (eq? (vector-ref ic 1) type) (equal? (vector-ref ic 2) forced))
      (vector-ref ic 3)
      (let ([e (element-at type elem forced)])
        (vector-set! ic 0 g) (vector-set! ic 1 type) (vector-set! ic 2 forced) (vector-set! ic 3 e)
        e)))

;; choice-field* : node String -> Symbol   the field holding the element: itself, or a choice member
;; (the engine's `choice-field`, reading the node without the contract a field read crosses)
(define (choice-field* node elem)
  (define sym (string->symbol elem))
  (if (fhir-ref node sym #f)
      sym
      (or (for/first ([k (in-list (fhir-field-names node))]
                      #:when (let ([n (symbol->string k)])
                               (and (> (string-length n) (string-length elem))
                                    (string-prefix? n elem)
                                    (char-upper-case? (string-ref n (string-length elem))))))
            k)
          sym)))

;; child-slot! : mslot String [type-name|#f] -> mslot   a slot for one occurrence of parent.elem: a
;; primitive's `value` is the primitive itself; a repeating element gets a new entry (an empty
;; object, written now, as the engine writes it); another is the element, written when it is set
(define (child-slot! parent elem [forced-type #f] [ic #f])
  (if (and (tslot-prim parent) (equal? elem "value"))
      parent
      (let* ([e (if ic (element-at/ic ic (tslot-type parent) elem forced-type) (element-at (tslot-type parent) elem forced-type))]
             [key (element-key e)]
             [prim (and (prim? (element-ty e)) (prim-code (element-ty e)))]
             [child-type (and (not prim) (narrowed (element-ty e) forced-type))])
        (cond
          [(element-list? e)
           (define l (list-at! (node-at! (mslot-place parent)) key))
           (define index (tlist-count l))
           (tlist-push! l empty-object)
           (make-slot (place-entry parent key index) child-type prim)]
          [else (make-slot (place-field parent key) child-type prim)]))))

;; ---- FHIRPath sites ---------------------------------------------------------------------------
;; A SiteCache is (sitec ast heads names asks? ready-of): what evaluating a site depends on the site
;; alone, kept per site (by identity): its expression, the heads of its paths (a head that holds a
;; source value where it is evaluated is that value, an external), the names it can read, whether it
;; asks a terminology question, and its ready forms by which heads are variables (`ready-of`: a
;; bitmask over `heads` -> Ready). A Ready is (cons Run Run|#f): the expression with those heads
;; made externals, made ready by FHIRPath's IR entry for the evaluator asked, and the same without
;; its `.value` steps (#f: it has none) — what the engine's `fp-items` does, kept per site.
(struct sitec (ast heads names asks? evaluator ready-of))
(define no-names (hash))
(define site-caches (make-ephemeron-hasheq))

;; site-cache : Site Evaluator -> SiteCache   (per site, evaluator and FHIRPath passes in force) Evaluator: 'default (FHIRPath's evaluator in force, as
;; the engine asks it) | 'ir-tree | 'ir-closure
(define (site-cache s evaluator)
  (define key (cons evaluator (current-ir-passes)))     ; FHIRPath's passes in force: its ready forms keep them
  (define known (hash-ref site-caches s #hash()))
  (or (hash-ref known key #f)
      (let* ([ast (fml-fhirpath-ast (map-site-origin s))]
             [c (sitec ast (for/vector ([h (in-list (remove-duplicates (free-names ast)))] #:when (member h (map-site-heads s))) h)
                       (map-site-heads s)
                       (asks-terminology? ast) evaluator (make-hasheqv))])
        (hash-set! site-caches s (hash-set known key c))
        c)))

;; ready : SiteCache (hash name -> list) -> Ready
(define (ready c named)
  (define heads (sitec-heads c))
  (define key (for/fold ([k 0]) ([h (in-vector heads)] [i (in-naturals)])
                (if (hash-has-key? named h) (bitwise-ior k (arithmetic-shift 1 i)) k)))
  (or (hash-ref (sitec-ready-of c) key #f)
      (let* ([bound (for/hash ([h (in-vector heads)] [i (in-naturals)] #:when (bitwise-bit-set? key i)) (values h #t))]
             [rewritten (rewrite-vars (sitec-ast c) bound)]
             [stripped (strip-value-steps rewritten)]
             [make (lambda (a) (if (eq? (sitec-evaluator c) 'default)
                                   (fhirpath-procedure a 'lenient)
                                   (fhirpath-procedure/evaluator a 'lenient (sitec-evaluator c))))]
             [r (cons (make rewritten) (and (not (equal? stripped rewritten)) (make stripped)))])
        (hash-set! (sitec-ready-of c) key r)
        r)))

;; site-items : SiteCache focus|#f Scope -> (listof item)   the expression over the focus with the
;; scope's source values it names as externals; any failure is nothing; an empty answer is asked
;; again without `.value` steps (the engine's `fp-items`)
(define (site-items c focus sc)
  (define names (sitec-names c))
  (define named
    (if (null? names)
        no-names
        (let ([vars (scope-vars sc)])
          (for/fold ([h (hash)]) ([n (in-list names)])
            (define v (hash-ref vars n unbound))
            (cond [(eq? v unbound) h]
                  [(tslot? v) (let ([read (readable v)]) (if read (hash-set h n (list read)) h))]
                  [else (hash-set h n (if (list? v) v (list v)))])))))
  (define externals (if (sitec-asks? c) (hash-set named "terminologies" (list (make-terminology/resolver (current-terminology-resolver)))) named))
  (define roots (if focus (list focus) '()))
  (define (try run) (with-handlers ([exn:fail? (lambda (_) '())]) (run roots externals)))
  (define rd (ready c named))
  (define r (try (car rd)))
  (if (and (null? r) (cdr rd)) (try (cdr rd)) r))

;; site-true? : SiteCache focus Scope -> Boolean   a where/check condition, read as FHIRPath reads
;; a collection where a Boolean is expected (the engine's `fp-true?`)
(define (site-true? c focus sc)
  (match (map item->system (site-items c focus sc))
    [(list (? boolean? b)) b]
    [(list _) #t]
    [_ #f]))

;; site-scalar : SiteCache focus|#f Scope -> JSON   the first item as JSON, 'null for none
(define (site-scalar c focus sc)
  (define items (site-items c focus sc))
  (if (null? items) 'null (item->jsexpr (car items))))

;; ---- errors ---------------------------------------------------------------------------------
;; run-place : Loc node -> diagnostic Loc
(define (run-place l node) (loc-of-ir l node))
;; rule-fail : MapRule format args … -> raises   the engine's rule-error, at the rule's Loc
(define (rule-fail r fmt . args)
  (define label (if (and (equal? (map-rule-label r) "") (null? (map-rule-sources r)))
                    (rule-label (map-rule-origin r))      ; (raises as the engine's does)
                    (map-rule-label r)))
  (raise-diagnostic (diagnostic 'fml 'transform 'error (format "Rule ~s: ~a" label (apply format fmt args))
                                (run-place (map-rule-loc r) (map-rule-origin r)))))
;; group-fail : MapGroup format args … -> raises   the engine's run-error about a group
(define (group-fail g fmt . args)
  (raise-diagnostic (diagnostic 'fml 'transform 'error (apply format fmt args) (run-place (map-group-loc g) (map-group-origin g)))))

;; ---- what a source selects ----------------------------------------------------------------------
;; source-label : MapSource -> String   `src.value`, as a message names it
(define (source-label s)
  (define ctx (map-ref-name-name (map-source-context s)))
  (if (map-source-element s) (string-append ctx "." (map-source-element s)) ctx))

;; source-values : MapRule MapSource Scope -> (listof value)   the context itself when the source
;; names no element; else the context's values of it (a choice: whichever member is there)
(define (source-values r s sc)
  (define name (map-ref-name-name (map-source-context s)))
  (define context (lookup sc name))
  (unless context (rule-fail r "unbound source variable ~a" name))
  (define element (map-source-element s))
  (cond [(not element) (list context)]
        [(fhir? context) (let ([v (fhir-ref context (choice-field* context element) '())])
                           (cond [(null? v) '()] [(list? v) v] [else (list v)]))]
        [(and (equal? element "value") (type-name-of context)) (list context)]
        [(tslot? context) (element-values (as-source context) element)]   ; a value being built, read
        [else '()]))

;; check-cardinality : MapRule MapSource Natural -> Void   `min..max`, or the run stops
(define (check-cardinality r s n)
  (define mn (map-source-min s)) (define mx (map-source-max s))
  (when (or mn mx)
    (define max (and mx (not (equal? mx "*")) (string->number mx)))
    (unless (and (>= n (or mn 0)) (or (not max) (<= n max)))
      (rule-fail r "~a has ~a value~a, and the rule takes ~a..~a"
                 (source-label s) n (if (= n 1) "" "s") (or mn 0) (or mx "*")))))

;; in-mode : MapRule MapSource (listof value) -> (listof value)   what the list mode keeps
(define (in-mode r s vs)
  (case (map-source-mode s)
    [(first) (if (pair? vs) (list (car vs)) '())]
    [(last) (if (pair? vs) (list (last vs)) '())]
    [(not_first) (if (pair? vs) (cdr vs) '())]
    [(not_last) (if (pair? vs) (drop-right vs 1) '())]
    [(only_one) (if (> (length vs) 1)
                    (rule-fail r "~a.~a matches ~a elements, only_one allows one"
                               (map-ref-name-name (map-source-context s)) (map-source-element s) (length vs))
                    vs)]
    [else vs]))

;; ---- calls ----------------------------------------------------------------------------------
;; arg-of : MapRule String Arg Scope (Site -> SiteCache) -> value   a call's argument: a variable's
;; value (an error when it has none), a literal, an expression's first item as JSON
(define (arg-of r callee a sc cache)
  (match a
    [(map-ref (map-ref-name name _)) (or (lookup sc name) (rule-fail r "group ~a: unbound argument ~a" callee name))]
    [(map-lit v) v]
    [(map-eval s) (site-scalar (cache s) #f sc)]))

;; call-scope : Ctx MapGroup (listof value) Scope -> Scope   the callee's parameters bound to the
;; values in order (as many as it has), the constants under them, the run's shares
(define (call-scope c g args sc)
  (for/fold ([s (scope (ctx-constants c) (scope-shares sc))])
            ([p (in-list (map-group-params g))] [v (in-list args)])
    ;; a value being built, given to a SOURCE parameter, is read as it stands (the engine's rule)
    (bind s (map-param-name p) (if (eq? (map-param-mode p) 'source) (as-source v) v))))

;; types-group-index : MapBody Ctx (hasheq fml-group -> Index) value slot -> Index | #f   the
;; `types` group the engine would run for an implicit copy of this value into this slot
(define (types-group-index c index-of typed-source slot slot-is-context?)
  (define g (cond [(and (fhir? typed-source) (tslot-type slot)) (types-group c (fhir-type typed-source) (tslot-type slot))]
                  [(and typed-source (not (fhir? typed-source)) (tslot-prim slot) (not slot-is-context?) (type-name-of typed-source))
                   => (lambda (st) (primitive-types-group c st (tslot-prim slot)))]
                  [else #f]))
  (and g (hash-ref index-of g)))

;; unknown-group-message : Ctx String -> String   the engine's words for a call nothing answers
(define (unknown-group-message c name)
  (format "unknown group ~a (the groups of this map~a: ~a)~a" name
          (if (pair? (cdr (ctx-maps c))) " and its imports" "")
          (string-join (map fml-group-name (all-groups c)) ", ")
          (let ([missing ((dynamic-require 'fml/transform 'unresolved-imports) (car (ctx-maps c)))])
            (if (null? missing) "" (format "; not found: the imported ~a" (string-join missing ", "))))))

(module+ test
  (require rackunit (only-in fhir/r5/schemas))
  ;; a target built in place reads as the engine's immutable value at every step
  (define root (root-slot (hash 'resourceType "Patient") 'Patient))
  (define n1 (child-slot! root "name"))
  (define n2 (child-slot! root "name"))
  ((tslot-set! (child-slot! n2 "family")) "B")
  ((tslot-set! (child-slot! n1 "family")) "A")
  (check-equal? (slot-value-of root) (hash 'resourceType "Patient" 'name (list (hash 'family "A") (hash 'family "B"))))
  ;; an object written whole, then written into: the written value's kind kept
  (define code (child-slot! root "maritalStatus"))
  ((tslot-set! code) (hasheq 'text "x"))
  ((tslot-set! (child-slot! code "coding")) (hasheq 'code "M"))
  (check-equal? (slot-value-of code) (hasheq 'text "x" 'coding (list (hasheq 'code "M"))))
  ;; a slot over a value that is no object: the object replaces it (as-hash)
  (define g (child-slot! root "gender"))
  ((tslot-set! g) "female")
  (check-equal? (hash-ref (slot-value-of root) 'gender) "female")
  ;; an entry whose list was written over with a shorter one raises as the engine does
  (define t1 (child-slot! root "telecom")) (define t2 (child-slot! root "telecom"))
  ((tslot-set! (child-slot! root "active")) #t)
  (hash-set! (tnode-table (place-value (mslot-place root))) 'telecom '())
  (check-exn #rx"list-ref" (lambda () (slot-value-of t2)))
  (check-exn exn:fail:contract? (lambda () ((tslot-set! t1) (hash))))
  ;; materialize: lists in order, n entries pushed in linear time
  (define big (root-slot (hash 'resourceType "Observation") 'Observation))
  (for ([i (in-range 1000)]) ((tslot-set! (child-slot! (child-slot! big "component") "id")) (number->string i)))
  (check-equal? (length (hash-ref (slot-value-of big) 'component)) 1000)
  ;; finalized in one pass as the engine finalizes the value
  (check-equal? (slot-final root) (finalize (slot-value-of root)))
  (check-equal? (slot-final big) (finalize (slot-value-of big)))
  (check-equal? (hash-ref (list-ref (hash-ref (slot-value-of big) 'component) 999) 'id) "999"))
