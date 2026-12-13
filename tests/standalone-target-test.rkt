#lang racket/base
;; A value created on its own — `src -> create('T') as model then { … }` — is a TARGET for the rules
;; and groups it is given to, and a SOURCE for those that read it. WHO's immunization guide writes
;; every one of its questionnaire maps so: a logical model is created, one imported group fills it
;; from the QuestionnaireResponse, the next reads it into a Bundle. (It was the bare JSON `{}`:
;; "target context immz is not a target".) Held on the engine and on both back ends of the
;; map-program, which must answer the same.
(require rackunit racket/list
         fhir/r5/schemas
         (only-in fhir/result/result ok-value)
         (only-in fhir/serialize/from-json from-json)
         (only-in fhir/data-source current-data-source resources->data-source)
         (only-in fml/parser/parse parse-fml)
         (only-in fml/transform run-map current-map-engine))

;; run : map-text source-JSON [structures] -> JSON | (cons 'error message)   on each engine, the same
(define (run text source [structures '()])
  (define src (ok-value (from-json source #:lenient? #t)))
  (define (on engine)
    (parameterize ([current-map-engine engine]
                   [current-data-source (resources->data-source structures)])
      (with-handlers ([exn:fail? (lambda (e) (cons 'error (exn-message e)))])
        (run-map (ok-value (parse-fml text)) src))))
  (define answers (for/list ([e '(engine ir)]) (on e)))
  (check-equal? (second answers) (first answers) "the map-program answers what the engine answers")
  ;; the reference back end of the map-program too
  (putenv "FML_IR" "tree")
  (check-equal? (on 'ir) (first answers) "its tree back end too")
  (putenv "FML_IR" "")
  (first answers))

(define response
  (hasheq 'resourceType "QuestionnaireResponse" 'status "completed"
          'item (list (hasheq 'linkId "family" 'answer (list (hasheq 'valueString "Chalmers")))
                      (hasheq 'linkId "given" 'answer (list (hasheq 'valueString "Peter")))
                      (hasheq 'linkId "given" 'answer (list (hasheq 'valueString "James"))))))

(test-case "a FHIR resource created on its own: filled by one group, read by the next"
  (define text #<<EOF
/// url = 'http://example.org/StructureMap/through-a-patient'
/// name = 'ThroughAPatient'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QR as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" alias Patient as source
uses "http://hl7.org/fhir/StructureDefinition/Bundle" alias Bundle as target

group main(source qr : QR, target bundle : Bundle) {
  qr -> create('Patient') as model then {
    qr then fill(qr, model) "fill";
    qr then write(model, bundle) "write";
  } "through";
}

group fill(source qr : QR, target patient : Patient) {
  qr -> patient.name as name then {
    qr.item as item where (linkId = 'family') then {
      item.answer as a -> name.family = (a.value) "family";
    } "families";
    qr.item as item where (linkId = 'given') then {
      item.answer as a -> name.given = (a.value) "given";
    } "givens";
  } "name";
}

group write(source patient : Patient, target bundle : Bundle) {
  patient -> bundle.type = 'collection' "type";
  patient.name as name -> bundle.entry as entry, entry.resource = create('Person') as person, person.name as written then {
    name.family as f -> written.family = f "family";
    name.given as g where (patient.name.given.count() = 2) -> written.given = g "given";
  } "person";
}
EOF
    )
  (check-equal? (run text response)
                (hash 'resourceType "Bundle" 'type "collection"
                      'entry (list (hash 'resource (hash 'resourceType "Person"
                                                         'name (list (hash 'family "Chalmers" 'given '("Peter" "James")))))))))

(test-case "a logical model created by its canonical, as WHO's maps write it"
  (define model
    (hasheq 'resourceType "StructureDefinition" 'id "Reading" 'url "http://example.org/StructureDefinition/Reading"
            'name "Reading" 'status "active" 'kind "logical" 'abstract #f 'type "Reading"
            'baseDefinition "http://hl7.org/fhir/StructureDefinition/Base" 'derivation "specialization"
            'differential
            (hasheq 'element
                    (list (hasheq 'id "Reading" 'path "Reading" 'min 0 'max "*")
                          (hasheq 'id "Reading.who" 'path "Reading.who" 'min 0 'max "1" 'type (list (hasheq 'code "string")))
                          (hasheq 'id "Reading.note" 'path "Reading.note" 'min 0 'max "*" 'type (list (hasheq 'code "string")))))))
  (define text #<<EOF
/// url = 'http://example.org/StructureMap/through-a-model'
/// name = 'ThroughAModel'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QR as source
uses "http://example.org/StructureDefinition/Reading" alias Reading as source
uses "http://hl7.org/fhir/StructureDefinition/Bundle" alias Bundle as target

group main(source qr : QR, target bundle : Bundle) {
  qr -> create('http://example.org/StructureDefinition/Reading') as model then {
    qr then fill(qr, model) "fill";
    qr then write(model, bundle) "write";
  } "through";
}

group fill(source qr : QR, target reading : Reading) {
  qr.item as item where (linkId = 'family') then {
    item.answer as a -> reading.who = (a.value) "who";
  } "families";
  qr.item as item where (linkId = 'given') then {
    item.answer as a -> reading.note = (a.value) "note";
  } "givens";
}

group write(source reading : Reading, target bundle : Bundle) {
  reading -> bundle.type = 'collection' "type";
  reading.who as who -> bundle.entry as entry, entry.resource = create('Patient') as patient, patient.name as name, name.family = who then {
    reading.note as note -> name.given = note "given";
  } "patient";
}
EOF
    )
  (check-equal? (run text response (list model))
                (hash 'resourceType "Bundle" 'type "collection"
                      'entry (list (hash 'resource (hash 'resourceType "Patient"
                                                         'name (list (hash 'family "Chalmers" 'given '("Peter" "James")))))))))

(test-case "read in the group that made it, and assigned whole"
  (define text #<<EOF
/// url = 'http://example.org/StructureMap/in-place'
/// name = 'InPlace'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QR as source
uses "http://hl7.org/fhir/StructureDefinition/Patient" alias Patient as target

group main(source qr : QR, target patient : Patient) {
  qr -> create('HumanName') as name, name.family = 'Chalmers', name.given = 'Peter' then {
    name.given as g -> patient.name as written, written.given = g, written.text = 'read back' "read";
    qr -> patient.name = name "whole";
  } "made";
}
EOF
    )
  (check-equal? (run text response)
                (hash 'resourceType "Patient"
                      'name (list (hash 'given '("Peter") 'text "read back")
                                  (hash 'family "Chalmers" 'given '("Peter"))))))

(test-case "a value a constructor made, read by an expression and given to a group (SDC's own map)"
  (define text #<<FML
/// url = 'http://example.org/StructureMap/coded'
/// name = 'Coded'

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QR as source
uses "http://hl7.org/fhir/StructureDefinition/Observation" alias Observation as target

group main(source qr : QR, target obs : Observation) {
  qr -> cc('http://loinc.org', '29463-7', 'Weight') as coding then code(qr, obs, coding) "coded";
}

group code(source qr : QR, target obs : Observation, target coding : CodeableConcept) {
  qr -> obs.code = (%coding) "code";
  qr where (%coding.coding.code = '29463-7') -> obs.status = 'final' "status";
}
FML
    )
  (check-equal? (run text response)
                (hash 'resourceType "Observation" 'status "final"
                      'code (hash 'coding (list (hash 'system "http://loinc.org" 'code "29463-7" 'display "Weight"))))))

;; Two more things the same published maps write, found beside the reference engine's answers:
(test-case "translate's output in another case; a choice given a type it does not take"
  (define text #<<FML
/// url = 'http://example.org/StructureMap/outputs'
/// name = 'Outputs'

conceptmap "cm" {
  prefix s = "http://example.org/from"
  prefix t = "http://example.org/to"

  s:a == t:b
}

uses "http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse" alias QR as source
uses "http://hl7.org/fhir/StructureDefinition/Observation" alias Observation as target

group main(source qr : QR, target obs : Observation) {
  qr.status as s -> obs.code as code, code.coding = translate('a', '#cm', 'coding') "translated";
  qr -> c('http://example.org/to', 'b') as coding then {
    coding -> obs.value = coding "value";
  } "choice";
}
FML
    )
  (define result (run text response))
  ;; 'coding' is the specification's `Coding`: an object, where it was the code alone
  (check-equal? (hash-ref (hash-ref result 'code) 'coding) (list (hash 'system "http://example.org/to" 'code "b")))
  ;; Observation.value[x] takes no Coding: the key says the type given (a validator refuses it)
  (check-equal? (hash-ref result 'valueCoding #f) (hash 'system "http://example.org/to" 'code "b"))
  (check-false (hash-ref result 'value #f)))
