#lang racket/base
;;; ir-workloads.rkt — the map runs the profile (fml/EXPERIMENTS.md) and ir-bench.rkt measure:
;;; the tutorial's cases, matchbox's maps over their sources, and three maps over large inputs made
;;; here (a QuestionnaireResponse of n items to a Patient and to an Observation of a component per
;;; reading; a Patient of many names and telecoms copied through groups).
;;; A Workload is (workload name cases); a WCase is (wcase name map sds source-json), run by
;;; `run-case`: the source read leniently, the map run under its logical models.
(require racket/list racket/string racket/file racket/port json racket/runtime-path
         (only-in fhir/r5/schemas)
         (only-in fhir/data-source current-data-source resources->data-source)
         (only-in fml/parser/parse parse-fml)
         (only-in fml/transform run-map uses-types)
         (only-in "matchbox-harness.rkt" tutorial-material smoke-pairs)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/result/result ok? ok-value))
(provide (struct-out workload) (struct-out wcase) workloads prepare! run-case read-source)

(struct workload (name cases) #:transparent)
(struct wcase (name map sds source) #:transparent)

(define-runtime-path vendor "vendor/matchbox")
(define (parse! text) (let ([r (parse-fml text)]) (if (ok? r) (ok-value r) (error 'parse "~a" text))))

(define tutorial
  (workload 'tutorial
            (for/list ([m (in-list (tutorial-material vendor))] #:unless (memq (list-ref m 4) '(skip)))
              (wcase (list-ref m 0) (parse! (list-ref m 1)) (list-ref m 2) (list-ref m 3)))))

(define smoke
  (workload 'matchbox
            (for/list ([p (in-list smoke-pairs)])
              (wcase (car p) (parse! (file->string (build-path vendor (car p)))) '()
                     (call-with-input-file (build-path vendor (cadr p)) read-json)))))

;; a QuestionnaireResponse of n items: name, gender, birthDate, then readings, and distractors
(define (big-qr n)
  (hasheq 'resourceType "QuestionnaireResponse" 'id "big" 'status "completed"
          'authored "2025-03-01T10:00:00Z" 'subject (hasheq 'reference "Patient/p1")
          'item (append
                 (list (hasheq 'linkId "name" 'answer (list (hasheq 'valueString "Ann Smith")))
                       (hasheq 'linkId "gender" 'answer (list (hasheq 'valueCoding (hasheq 'system "http://hl7.org/fhir/administrative-gender" 'code "female"))))
                       (hasheq 'linkId "birthDate" 'answer (list (hasheq 'valueDate "1960-02-03"))))
                 (for/list ([i (in-range n)])
                   (case (modulo i 3)
                     [(0) (hasheq 'linkId "systolic" 'text "Systolic" 'answer (list (hasheq 'valueDecimal (+ 100 (modulo i 50)))))]
                     [(1) (hasheq 'linkId "diastolic" 'text "Diastolic" 'answer (list (hasheq 'valueDecimal (+ 60 (modulo i 30)))))]
                     [else (hasheq 'linkId (format "note-~a" i) 'text "Note" 'answer (list (hasheq 'valueString (format "note ~a" i))))])))))

(define qr2patient (parse! #<<EOF
map "http://example.org/StructureMap/qr2patient" = "QR2Patient"
uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" as target
group main(source src : QuestionnaireResponse, target tgt : Patient) {
  src.item as item where (linkId = 'name') then {
    item.answer as a -> tgt.name as n then {
      a.value as v -> n.text = v "name-text";
    } "name";
  } "name-item";
  src.item as item where (linkId = 'gender') -> tgt.gender = (item.answer.value.code) "gender";
  src.item as item where (linkId = 'birthDate') then {
    item.answer as a -> tgt.birthDate = (a.value) "birthDate";
  } "birthDate-item";
}
EOF
))
(define qr2obs (parse! #<<EOF
map "http://example.org/StructureMap/qr2obs" = "qr2obs"
uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QuestionnaireResponse as source
uses "http://hl7.org/fhir/StructureDefinition/Observation" alias Observation as target
group main(source src : QuestionnaireResponse, target tgt : Observation) {
  src.id as i -> tgt.id = append(i, '-bp') "id";
  src -> tgt.status = 'final' "status";
  src -> tgt.code = cc('http://loinc.org', '85354-9', 'Blood pressure panel') "code";
  src.subject as s -> tgt.subject = s "subject";
  src.authored as a -> tgt.effective = a "when";
  src.item as item where (linkId = 'systolic') -> tgt.component as c, c.code = cc('http://loinc.org', '8480-6', 'Systolic') then reading(item, c) "systolic";
  src.item as item where (linkId = 'diastolic') -> tgt.component as c, c.code = cc('http://loinc.org', '8462-4', 'Diastolic') then reading(item, c) "diastolic";
  src.item as item where (linkId.startsWith('note')) -> tgt.note as n then {
    item.answer as a then { a.value as v -> n.text = v "t"; } "a";
  } "notes";
}
group reading(source item, target c) {
  item.answer as ans then {
    ans.value as v -> c.value = qty(v, 'mm[Hg]', 'http://unitsofmeasure.org', 'mm[Hg]') "value";
  } "answer";
}
EOF
))
;; a Patient with many names and telecoms, copied through `types` groups
(define (big-patient n)
  (hasheq 'resourceType "Patient" 'id "p1" 'active #t 'gender "female" 'birthDate "1960-02-03"
          'name (for/list ([i (in-range n)]) (hasheq 'use "official" 'family (format "Fam~a" i) 'given (list "Ann" (format "G~a" i))))
          'telecom (for/list ([i (in-range n)]) (hasheq 'system "phone" 'value (format "555-~a" i) 'use "home"))))
(define pat2pat (parse! #<<EOF
map "http://example.org/StructureMap/pat2pat" = "pat2pat"
uses "http://hl7.org/fhir/StructureDefinition/Patient" alias Patient as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" alias Patient as target
group main(source src : Patient, target tgt : Patient) {
  src.id -> tgt.id;
  src.active -> tgt.active;
  src.gender -> tgt.gender;
  src.birthDate -> tgt.birthDate;
  src.name as s -> tgt.name as t then hn(s, t);
  src.telecom as s where (system = 'phone') -> tgt.telecom as t then cp(s, t);
}
group hn(source s : HumanName, target t : HumanName) {
  s.use -> t.use;
  s.family as f -> t.family = f;
  s.given as g -> t.given = g;
}
group cp(source s : ContactPoint, target t : ContactPoint) {
  s.system -> t.system;
  s.value as v -> t.value = v;
  s.use -> t.use;
}
EOF
))

(define big
  (workload 'big
            (list (wcase "qr2patient-600" qr2patient '() (big-qr 600))
                  (wcase "qr2obs-600" qr2obs '() (big-qr 600))
                  (wcase "pat2pat-200" pat2pat '() (big-patient 200)))))

(define workloads (list tutorial smoke big))

;; prepare! : wcase -> void   the map's types registered under its logical models
(define (prepare! c)
  (parameterize ([current-data-source (resources->data-source (wcase-sds c))])
    (uses-types (wcase-map c))))
;; read-source : wcase -> node   the source read leniently (lazy)
(define (read-source c) (ok-value (from-json (wcase-source c) #:lenient? #t)))
;; run-case : wcase [node] -> jsexpr | (list 'error msg)
(define (run-case c [node (read-source c)] #:run [run run-map])
  (parameterize ([current-data-source (resources->data-source (wcase-sds c))])
    (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))])
      (run (wcase-map c) node))))
(provide make-case)
;; make-case : n -> (listof wcase)   the big workloads at size n
(define (make-case n)
  (list (wcase "qr2patient" qr2patient '() (big-qr n))
        (wcase "qr2obs" qr2obs '() (big-qr n))
        (wcase "pat2pat" pat2pat '() (big-patient (quotient n 3)))))
