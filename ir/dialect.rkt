#lang racket/base

;;; ir/dialect.rkt — a map's map-program as a dialect of the IR's text: `#lang fhir/ir fml`
;;; (fhir/ir/lang/dialect; docs/core-ir.md 3.6).
;;;
;;; A map-program is held to what ir.rkt holds a lowered map to: its shape and scopes (fhir/ir/map's
;;; `verify-map`), each FHIRPath site in FHIRPath's dialect with its steps held to their types (a
;;; slot written is checked, one left out is not asked for). It is NOT run from its text: a map's run
;;; reads the language's own nodes and world (its `uses` registered, its imports resolved, the
;;; engine's context: ir.rkt `prepared-of`), which the program names as origins and does not hold.
;;; The FHIR release is the unit's (R5 when it names none and the process has loaded none).

(require (only-in fhir/ir/check verify)
         (only-in fhir/ir/map verify-map)
         (only-in fhir/ir/ast map-program-groups)
         (only-in fhir/ir/schema-check fhir-step-problem)
         (only-in fhir/ir/lang/dialect ir-dialect)
         (only-in fhir/release release-named release-in-force release-name load-release-types!)
         (only-in fhirpath/ir/catalogue fhirpath-dialect))

(provide dialect)

;; prepare! : Symbol|#f -> Void   the release's types (one release to a process)
(define (prepare! r)
  (define now (release-in-force))
  (define want (and r (release-named (symbol->string r) #:who 'fhir/ir)))
  (cond [(and now want (not (equal? (release-name now) (release-name want))))
         (raise-user-error 'fhir/ir "the program is for FHIR ~a, and this process reads FHIR ~a (one release to a process)"
                           (release-name want) (release-name now))]
        [now (void)]
        [else (load-release-types! (or want (release-named "R5")))]))

;; problems : Program -> (listof Problem)
(define (problems p)
  (verify-map (map-program-groups p)
              #:verify-site (lambda (q) (verify q #:dialect fhirpath-dialect #:step-check fhir-step-problem))))

(define dialect (ir-dialect 'fml '(map-program) 'R5 prepare! problems values '(closure tree) #f))
