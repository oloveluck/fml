#lang racket/base

;;; versions-test.rkt — one map under FHIR R4, R5 and R6.
;;;
;;; The engine reads and writes by the types a process has loaded, one FHIR version to a process;
;;; `raco fml … --fhir-version 4.0.1|5.0.0|6.0.0-ballot4` (a version as fhir/release reads one: `6.0.0` and `R6` too) says which (R5 unless said), so each version is
;;; run here as a command of its own. The map writes a MedicationRequest's medication as R5 and R6
;;; hold it (`medication.concept`); R4 holds it as `medicationCodeableConcept`, so under R4 the
;;; same map's result is refused by the check, at the rule that wrote it.

(require rackunit racket/file racket/port racket/string racket/system json)

(define map-text
  (string-append
   "/// url = \"http://example.org/fhir/StructureMap/order\"\n/// name = \"Order\"\n\n"
   "uses \"http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse\" alias QR as source\n"
   "uses \"http://hl7.org/fhir/StructureDefinition/MedicationRequest\" alias MR as target\n\n"
   "group Order(source src : QR, target tgt : MR) {\n"
   "  src -> tgt.status = 'active', tgt.intent = 'order' \"fixed\";\n"
   "  src.subject as s -> tgt.subject = s \"subject\";\n"
   "  src.authored as a -> tgt.authoredOn = a \"when\";\n"
   "  src.item as item where (linkId = 'drug') -> tgt.medication as m then {\n"
   "    item.answer as ans -> m.concept as c then {\n"
   "      ans.value as v -> c.coding = v \"coding\";\n"
   "    } \"answer\";\n"
   "  } \"drug\";\n"
   "}\n"))
(define form
  (string-append
   "{\"resourceType\":\"QuestionnaireResponse\",\"id\":\"q1\",\"questionnaire\":\"http://example.org/Questionnaire/order\","
   "\"status\":\"completed\",\"subject\":{\"reference\":\"Patient/ann\"},\"authored\":\"2026-01-05T10:00:00Z\","
   "\"item\":[{\"linkId\":\"drug\",\"answer\":[{\"valueCoding\":{\"system\":\"http://www.nlm.nih.gov/research/umls/rxnorm\",\"code\":\"1049502\"}}]}]}"))

(define dir (make-temporary-directory "fml-versions-~a"))
(define map-file (path->string (build-path dir "order.map")))
(define form-file (path->string (build-path dir "q1.json")))
(display-to-file map-text map-file)
(display-to-file form form-file)

;; fml : string ... -> (values stdout stderr exit-code)   `raco fml` with these arguments
(define (fml . args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define code
    (parameterize ([current-output-port out] [current-error-port err] [current-directory dir])
      (apply system*/exit-code (find-executable-path "racket") "-l-" "raco" "fml" args)))
  (values (get-output-string out) (get-output-string err) code))

(for ([version (in-list '("5.0.0" "6.0.0" "6.0.0-ballot4" "R6"))])
  (test-case (format "FHIR ~a: the map runs, and its result is valid" version)
    (define-values (out err code) (fml map-file "--transform" form-file "--fhir-version" version))
    (check-equal? code 0 err)
    (define made (string->jsexpr out))
    (check-equal? (hash-ref (car (hash-ref (hash-ref (hash-ref made 'medication) 'concept) 'coding)) 'code) "1049502")
    (check-equal? (hash-ref made 'authoredOn) "2026-01-05T10:00:00Z")
    (define-values (_out check-err check-code) (fml "check" map-file "--examples" form-file "--fhir-version" version))
    (check-equal? check-code 0 check-err)
    (check-regexp-match #rx"0 findings, 1 example validated" check-err)))

(test-case "FHIR 4.0.1: what the map writes is no element of R4's MedicationRequest, said at the rule"
  (define-values (_out err code) (fml "check" map-file "--examples" form-file "--fhir-version" "4.0.1"))
  (check-equal? code 1)
  (check-regexp-match #rx"order.map:13:[0-9]+: fml validate error: .*element 'medication' is not defined at MedicationRequest" err))

(test-case "a target element the version lacks is a finding of the check"
  (define bad (path->string (build-path dir "bad.map")))
  (display-to-file (string-replace map-text "tgt.authoredOn" "tgt.authoredOnn") bad)
  (define-values (_out err code) (fml "check" bad "--fhir-version" "6.0.0"))
  (check-equal? code 1)
  (check-regexp-match #rx"`authoredOnn` is not an element of MedicationRequest \\(did you mean `authoredOn`\\?\\)" err))

(test-case "a version the tool does not read is a usage error"
  (define-values (_out err code) (fml map-file "--transform" form-file "--fhir-version" "3.0.2"))
  (check-equal? code 2)
  (check-regexp-match #rx"--fhir-version 4.0.1\\|5.0.0\\|6.0.0" err))

;; A program that brought its own FHIR version keeps it: the checker and the registry used to
;; load R5's types whatever was there, and R5's then stood where the program's R4 types had been.
(test-case "a program's own FHIR version is kept when a result is checked"
  (define out (open-output-string))
  (define code
    (parameterize ([current-output-port out] [current-error-port (open-output-nowhere)])
      (system*/exit-code (find-executable-path "racket") "-l" "racket/base" "-l" "fhir/r4/schemas" "-e"
                         (string-append
                          "(require fml/parser/parse fml/check fml/schema fhir/result/result json)"
                          "(define m (ok-value (parse-fml (call-with-input-file " (format "~s" map-file) " (lambda (i) (let loop ([s \"\"]) (define l (read-line i)) (if (eof-object? l) s (loop (string-append s l \"\\n\")))))))))"
                          "(void (check-map/examples m (list (call-with-input-file " (format "~s" form-file) " read-json))))"
                          "(write (and (element-of 'MedicationRequest \"reasonCode\") #t))"))))
  (check-equal? code 0)
  (check-equal? (get-output-string out) "#t"))

(delete-directory/files dir)
