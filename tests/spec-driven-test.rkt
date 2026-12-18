#lang racket/base

;;; tests/spec-driven-test.rkt — the family's first rule (the fhir repository's CLAUDE.md, "The rule:
;;; everything is spec driven"), held for the modules where the mapping language meets FHIR: the
;;; StructureMap's codes (transforms, list modes, group type modes, input modes), a ConceptMap's
;;; relationships and R4 equivalences, what the checker reads of a validation's issues, a contact
;;; point's system and an identifier's type are named through what the fhir package generates from
;;; the core packages (fhir/core/r4, fhir/core/r5), none typed as text. Each exception is named with
;;; its reason. The language's own text (lexer, parser, printer, editor support) is the mapping
;;; language's words, not FHIR's codes, and is not held here.

(module+ test
  (require rackunit fhir/kernel/spec-driven
           (prefix-in r4: fhir/core/r4/codes) (prefix-in r5: fhir/core/r5/codes))
  (define sets (append r5:code-sets r4:code-sets))
  (define value "an element named value: a primitive's own value")
  (define (held file allowed)
    (test-case file
      (check-equal? (literal-problems (collection-file-path file "fml") #:code-sets sets #:allowed allowed)
                    '())))
  (held "structuremap.rkt"
        '(("=" . "the mapping language's operator in a concept map block")
          ("types" . "the mapping language's group flag, written <<types>>")))
  (held "transform.rkt"
        `(("value" . ,value)
          ("reference" . "an element named reference: what fits a primitive from an object")
          ("match" . "the name of $translate's output part")
          ("0" . "a hexadecimal digit written before another")
          ("xml" . "a format escape() writes to, the specification's word for it")
          ("string" . "the name of FHIR's string primitive type: what a transform answers")
          ("date" . "the name of FHIR's date primitive type: what a date value is")))
  (held "check.rkt"
        '(("0" . "a FHIR version's minor number") ("4" . "a FHIR version's major number")))
  (held "operations.rkt" '(("source" . "the name of $transform's input")))
  (held "schema.rkt"
        '(("id" . "the name of FHIR's id primitive type") ("uuid" . "the name of FHIR's uuid primitive type")
          ("url" . "the name of FHIR's url primitive type")
          ("markdown" . "the name of FHIR's markdown primitive type")
          ("string" . "the name of FHIR's string primitive type") ("date" . "the name of FHIR's date primitive type")
          ("uri" . "the name of FHIR's uri primitive type") ("xhtml" . "the name of FHIR's xhtml primitive type")))
  (held "workspace.rkt"
        '(("transform" . "the name of a run's kind")
          ("source" . "a column of a run's table") ("target" . "a column of a run's table")
          ("resource" . "a column of a run's table"))))
