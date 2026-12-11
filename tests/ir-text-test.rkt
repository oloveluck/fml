#lang racket/base

;;; ir-text-test.rkt — the IR's text (fhir/ir/print's complete mode, fhir/ir/read) is lossless on every
;;; map-program a map lowers to. THE LAW, for each program p and its text t = (ir->text p):
;;;   (text->ir t) is p (equal?: groups, rules, sources, targets, calls, every site's FHIRPath program,
;;;   the origins — the language's own nodes, written as Racket writes them — and the Locs), and
;;;   (ir->text (text->ir t)) is t.
;;; Over the corpora's maps (tests/ir-harness.rkt `corpus-cases`: the tutorial's, matchbox's, HL7's
;;; structure-mapping tests'), each in its own world (its structures as the data source), and maps
;;; grown at random (tests/ir-generate.rkt). Each program read back verifies as `#lang fhir/ir fml`
;;; verifies it (fml/ir/dialect).

(require rackunit racket/list
         (only-in fhir/r5/schemas)
         (only-in fhir/ir/print ir->text)
         (only-in fhir/ir/read text->ir)
         (only-in fhir/ir/lang/dialect ir-dialect-verify)
         (only-in fml/transform uses-types)
         (only-in fml/ir map-program-of)
         (only-in fml/ir/dialect dialect)
         (only-in fhir/data-source current-data-source resources->data-source)
         "ir-harness.rkt" "ir-generate.rkt")

;; program-of : MapCase -> Program | #f   the map's program in its world (#f: it lowers to none)
(define (program-of c)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (parameterize ([current-data-source (resources->data-source (mcase-sds c))])
      (uses-types (mcase-map c))
      (map-program-of (mcase-map c)))))

(define (law-problem p)
  (define t (ir->text p))
  (define q (with-handlers ([exn:fail? (lambda (e) (exn-message e))]) (text->ir t)))
  (cond [(string? q) (format "the text does not read: ~a" q)]
        [(not (equal? q p)) "read back, another program"]
        [(not (equal? (ir->text q) t)) "printed again, another text"]
        [(pair? ((ir-dialect-verify dialect) q)) (format "read back, it does not verify: ~s" ((ir-dialect-verify dialect) q))]
        [else #f]))

;; distinct : (listof MapCase) -> (listof MapCase)   one case for each map (by identity)
(define (distinct cases) (remove-duplicates cases eq? #:key mcase-map))

(for ([group (in-list (list (cons "corpus" (distinct (corpus-cases))) (cons "generated" (distinct (generated-cases 11 300)))))])
  (define programs (filter values (map program-of (cdr group))))
  (define bad (for*/list ([p (in-list programs)] [why (in-value (law-problem p))] #:when why) why))
  (printf "  ir text, ~a maps: ~a maps, ~a programs, ~a break the law\n" (car group) (length (cdr group)) (length programs) (length bad))
  (for ([b (in-list (take bad (min 3 (length bad))))]) (printf "    ~a\n" b))
  (check-equal? bad '() (car group))
  (check-true (> (length programs) 20) (car group)))
