#lang racket/base

;;; ir-harness.rkt — the map-program held to the engine: the same maps over the same sources, run by
;;; the engine (transform.rkt) and by every IR arm, through fhir/ir/harness's `differential`; every
;;; WHOLE outcome compared, not a pass count.
;;;
;;; An Outcome (`run-arm`) is (list Result Empties Log Reads):
;;;   Result  : (list 'value JSON) | (list 'diagnostic Diagnostic) | (list 'error Message)
;;;             what the run answered, or what it raised — a rule's error is compared WHOLE: its
;;;             message, its kind and its place (fhir/diagnostic's struct)
;;;   Empties : (listof (cons Index EmptyReason))   `current-empty-targets` as the run left it, each
;;;             target by its place among the map's targets (what fml's `validate-result` reads)
;;;   Log     : (listof String)   what the map's `log(…)` said, in order
;;;   Reads   : what the run read of the lazy source and left out (fhir/serialize/lenient
;;;             `node-drops #:read-only? #t`): a back end reads the source as the engine does
;;; A random identifier (`uuid()`, a reference to a target given one) is read as "UUID".
;;; An Arm is one of:
;;;   'engine          transform.rkt's own engine (FHIRPath as FHIRPath has it in force)
;;;   'tree            the map-program's reference back end, its sites on FHIRPath's ir-tree, no passes
;;;   'closure         the staged back end, its sites on FHIRPath's evaluator in force, no passes
;;;   'closure+passes  the staged back end with FHIRPath's passes in force
;;;   'tiered          what `run-map` does by default (`tiered-run-map`), with a budget of one rule: asked
;;;                    twice of fresh sources, the first run the engine's (unless an earlier case
;;;                    has already spent the map's budget), the second the map-program's; the two
;;;                    outcomes must be one, and that one is compared with the engine's
;;; A MapCase is (mcase name map sds source): a parsed map, the resources its run sees as the data
;;; source (logical models), and the source as JSON.

(require racket/list racket/string racket/file racket/match racket/path json racket/runtime-path
         (only-in fhir/r5/schemas)
         fml/parser/ast
         (only-in fml/parser/parse parse-fml)
         (only-in fml/transform uses-types current-empty-targets current-fml-log current-map-compile-after)
         (only-in (submod fml/transform internal) engine-run-map tiered-run-map)
         (only-in fml/ir ir-run-map current-map-arm map-program-of map-problems)
         (only-in fhirpath/ir/optimize current-ir-passes)
         (only-in fhir/data-source current-data-source resources->data-source)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/serialize/lenient node-drops)
         (only-in fhir/result/result ok? ok-value)
         (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic diagnostic? diagnostic-message
                  diagnostic-lang diagnostic-phase diagnostic-severity diagnostic-loc)
         fhir/ir/harness)

(provide (struct-out mcase) arms run-arm map-report corpus-cases changed-cases source-changes parse-map! map-targets)

(struct mcase (name map sds source) #:transparent)
(define arms '(engine tree closure closure+passes tiered))

;; parse-map! : String [source-name] -> fml-map   (raises when it does not parse)
(define (parse-map! text [source #f])
  (define r (parse-fml text #:source source))
  (if (ok? r) (ok-value r) (error 'parse-map! "does not parse: ~a" text)))

;; map-targets : fml-map -> (listof fml-target)   every target, in the map's order
(define (map-targets m)
  (define (rule-targets r) (append (fml-rule-targets r) (append-map rule-targets (fml-rule-nested r))))
  (append-map (lambda (g) (append-map rule-targets (fml-group-rules g))) (fml-map-groups m)))

;; uuids : any -> any   every random identifier written as "UUID"
(define uuid-rx #px"[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}")
(define (uuids v)
  (cond [(string? v) (regexp-replace* uuid-rx v "UUID")]
        [(hash? v) (for/hash ([(k x) (in-hash v)]) (values k (uuids x)))]
        [(list? v) (map uuids v)]
        [(pair? v) (cons (uuids (car v)) (uuids (cdr v)))]
        [(diagnostic? v) (diagnostic (diagnostic-lang v) (diagnostic-phase v) (diagnostic-severity v)
                                     (uuids (diagnostic-message v)) (diagnostic-loc v))]
        [(struct? v) (let ([vec (struct->vector v)]) (cons (vector-ref vec 0) (map uuids (cdr (vector->list vec)))))]
        [else v]))

;; runner-of : Arm -> (fml-map node -> JSON)
(define (runner-of arm)
  (case arm
    [(engine) engine-run-map]
    [(tree) (lambda (m n) (parameterize ([current-map-arm 'tree] [current-ir-passes '()]) (ir-run-map m n)))]
    [(closure) (lambda (m n) (parameterize ([current-map-arm 'closure] [current-ir-passes '()]) (ir-run-map m n)))]
    [(closure+passes) (lambda (m n) (parameterize ([current-map-arm 'closure]) (ir-run-map m n)))]
    [(tiered) (lambda (m n) (parameterize ([current-map-compile-after 1]) (tiered-run-map m n)))]))

;; run-arm : Arm MapCase -> Outcome   (the tiered arm: both sides of its switch, which must agree)
(define (run-arm arm c)
  (cond [(eq? arm 'tiered)
         (define first (run-once arm c))
         (define second (run-once arm c))
         (if (equal? first second) first (list 'the-tier-disagrees-with-itself first second))]
        [else (run-once arm c)]))
;; run-once : Arm MapCase -> Outcome
(define (run-once arm c)
  (define m (mcase-map c))
  (define empties (make-hasheq))
  (define log '())
  (parameterize ([current-data-source (resources->data-source (mcase-sds c))]
                 [current-empty-targets empties]
                 [current-fml-log (lambda (s) (set! log (cons s log)))])
    (define node+
      (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))])
        (uses-types m)
        (let ([r (from-json (mcase-source c) #:lenient? #t)]) (if (ok? r) (ok-value r) (list 'error "the source does not read")))))
    (define result
      (cond [(pair? node+) node+]
            [else (with-handlers ([exn:fail:diagnostic? (lambda (e) (list 'diagnostic (exn:fail:diagnostic-diagnostic e)))]
                                  [exn:fail? (lambda (e) (list 'error (exn-message e)))])
                    (list 'value ((runner-of arm) m node+)))]))
    (define targets (map-targets m))
    (uuids
     (list result
           (sort (for/list ([(t r) (in-hash empties)]) (cons (or (index-where targets (lambda (x) (eq? x t))) -1) r)) < #:key car)
           (reverse log)
           (if (pair? node+) '() (node-drops node+ #:read-only? #t))))))

;; map-report : (listof MapCase) [(listof Arm)] -> Report   every case on every arm, the engine the
;; reference; every program verified first (its world: the case's data source)
(define (map-report cases [arm-list arms])
  (differential (for/list ([c (in-list cases)]) (ir-case (mcase-name c) c c))
                arm-list
                #:run (lambda (arm program input) (list 'value (run-arm arm input)))
                #:verify (lambda (c)
                           (with-handlers ([exn:fail? (lambda (e) (list (exn-message e)))])
                             (parameterize ([current-data-source (resources->data-source (mcase-sds c))])
                               (uses-types (mcase-map c))
                               (map-problems (map-program-of (mcase-map c))))))))

;; ---- the corpora -------------------------------------------------------------------------------
(define-runtime-path vendor "vendor")
(define (json-files dir) (sort (for/list ([f (in-list (directory-list dir #:build? #t))] #:when (regexp-match? #rx"[.]json$" (path->string f))) f)
                               string<? #:key path->string))
(define (map-files dir) (sort (for/list ([f (in-list (directory-list dir #:build? #t))] #:when (regexp-match? #rx"[.]map$" (path->string f))) f)
                              string<? #:key path->string))
(define (read-json-file f)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (string->jsexpr (regexp-replace #rx"^\uFEFF" (file->string f) ""))))
(define (parsed f) (let ([r (parse-fml (file->string f) #:source (path->string (file-name-from-path f)))]) (and (ok? r) (ok-value r))))

;; corpus-cases : -> (listof MapCase)   every tutorial map over every source of its step; every
;; top-level matchbox map over every matchbox source; every map of HL7's structure-mapping tests over
;; every source of theirs
(define (corpus-cases)
  (define tutorial (build-path vendor "matchbox" "tutorial"))
  (append
   (for*/list ([step (in-list (sort (directory-list tutorial) string<? #:key path->string))]
               #:when (directory-exists? (build-path tutorial step "map"))
               [sds (in-value (map read-json-file (json-files (build-path tutorial step "logical"))))]
               [f (in-list (map-files (build-path tutorial step "map")))]
               [m (in-value (parsed f))] #:when m
               [s (in-list (json-files (build-path tutorial step "source")))])
     (mcase (format "~a/~a/~a" step (file-name-from-path f) (file-name-from-path s)) m sds (read-json-file s)))
   (corpus-cross "matchbox" (build-path vendor "matchbox"))
   (corpus-cross "structure-mapping" (build-path vendor "structure-mapping"))))

;; changed-cases : (listof MapCase) -> (listof MapCase)   each case's source changed in one way, every
;; way down to three levels: an element removed, a value replaced by a text, a number, a boolean or
;; an empty object, a list's first entry doubled
(define (changed-cases cases)
  (for*/list ([c (in-list cases)] [(v i) (in-parallel (in-list (source-changes (mcase-source c))) (in-naturals))])
    (mcase (format "~a~~~a" (mcase-name c) i) (mcase-map c) (mcase-sds c) v)))

;; source-changes : JSON -> (listof JSON)
(define (source-changes j [depth 3])
  (define (at-key h k f) (hash-set h k (f (hash-ref h k))))
  (cond
    [(zero? depth) '()]
    [(hash? j)
     (append*
      (for/list ([k (in-list (sort (hash-keys j) symbol<?))] #:unless (eq? k 'resourceType))
        (define v (hash-ref j k))
        (append (list (hash-remove j k))
                (for/list ([x (in-list (list "x" 7 #t (hasheq)))] #:unless (equal? x v)) (hash-set j k x))
                (for/list ([w (in-list (source-changes v (sub1 depth)))]) (hash-set j k w)))))]
    [(and (list? j) (pair? j))
     (append (list (cons (car j) j))
             (for/list ([w (in-list (source-changes (car j) depth))]) (cons w (cdr j))))]
    [else '()]))

;; corpus-cross : String dir -> (listof MapCase)   each map of the directory over each source of it
;; that reads as a resource
(define (corpus-cross label dir)
  (define sources (for/list ([f (in-list (json-files dir))] #:when (let ([j (read-json-file f)]) (and (hash? j) (hash-ref j 'resourceType #f)
                                                                                                     (not (equal? (hash-ref j 'resourceType) "StructureMap")))))
                    f))
  (for*/list ([f (in-list (map-files dir))] [m (in-value (parsed f))] #:when m [s (in-list sources)])
    (mcase (format "~a/~a/~a" label (file-name-from-path f) (file-name-from-path s)) m '() (read-json-file s))))
