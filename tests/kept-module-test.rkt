#lang racket/base

;;; kept-module-test.rkt — a built `#lang fml` module holds what its build computed.
;;;
;;; A map is parsed and checked when its module is built. The built module keeps the AST, where
;;; its rules were written and the StructureMap, so loading it and running it parse nothing:
;;;   1. it loads with no parser (the mapping language's or FHIRPath's), no checker and no
;;;      terminology service, and one transform loads none of them either;
;;;   2. what it provides is what the functions give for the same text;
;;;   3. a rule that fails when the map runs is still named at its line — the positions are in the
;;;      module, they are not read from the text again;
;;;   4. over every corpus map: the positions taken from a parsed map, put onto a copy of it, are
;;;      the positions of the parsed map, node for node;
;;;   6. a program that PARSES a map — one that reads, one that is refused — loads the parser
;;;      written by hand and nothing of the published grammar (parser/grammar.rkt) or of brag's
;;;      parser: the grammar is the tests' (tests/descent-test.rkt holds the parser to it).

(require rackunit racket/file racket/fasl racket/port racket/system
         (submod fhir/lang/kept testing)
         (only-in fml/parser/parse parse-fml)
         (only-in fml/structuremap fml->structuremap)
         (only-in fml/located positions-of with-positions)
         (only-in fhir/result/result ok? ok-value)
         (only-in fhir/diagnostic exn:fail:diagnostic? exn:fail:diagnostic-diagnostic diagnostic-loc loc-line loc-source))

(define dir (make-temporary-directory "fml-kept-~a"))
(define (write! name text)
  (define file (build-path dir name))
  (call-with-output-file file #:exists 'truncate (lambda (o) (void (write-string text o))))
  file)

(define body (string-append
              "/// url = 'http://example.org/StructureMap/kept'\n"
              "/// name = 'Kept'\n"
              "\n"
              "uses \"http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse\" as source\n"
              "uses \"http://hl7.org/fhir/StructureDefinition/Patient\" as target\n"
              "\n"
              "group main(source src : QuestionnaireResponse, target tgt : Patient) {\n"
              "  src.item as item where (linkId = 'gender') -> tgt.gender = (item.answer.value) \"gender\";\n"
              "  src.item as item where (linkId = 'born') check (answer.exists()) -> tgt.birthDate = (item.answer.value) \"born\";\n"
              "}\n"))
(define file (write! "kept.map" (string-append "#lang fml\n" body)))
(define (qr . items)
  (hasheq 'resourceType "QuestionnaireResponse" 'status "completed"
          'item (for/list ([i (in-list items)])
                  (if (cdr i)
                      (hasheq 'linkId (car i) 'answer (list (hasheq (cadr i) (cddr i))))
                      (hasheq 'linkId (car i))))))
(define good (qr '("gender" valueString . "female") '("born" valueDate . "1950-05-01")))
(define unanswered (qr '("born" . #f)))                    ; the `check` of line 10 fails

(define heavy '("fml/parser/parse.rkt" "fml/parser/grammar.rkt" "fml/parser/lexer-rules.rkt" "br-parser-tools/lex.rkt" "fml/check.rkt"
                "fhirpath/parser/parse.rkt" "fhir/terminology/service.rkt"))

;; built : -> (values structuremap result declared-at-load declared-after-a-run failure)
;; the module built as `raco make` builds it, then loaded and run in a namespace of its own
(define (built)
  (build! file)
  (in-new-namespace
   (lambda ()
     (define transform (dynamic-require file 'transform))
     (define (declared) (filter declared? heavy))
     (define at-load (declared))
     (define result (transform good))
     (values (dynamic-require file 'structuremap) result at-load (declared)
             (with-handlers ([(lambda (e) #t) values]) (transform unanswered))))))

(define-values (structuremap result at-load after-run failure) (built))

;; 1. nothing that reads or checks text is loaded, at load or by a run
(check-equal? at-load '() "a built module loads no parser, checker or terminology service")
(check-equal? after-run '() "and running it loads none")

;; 2. what the functions give for the same text
(check-equal? result (hash 'resourceType "Patient" 'gender "female" 'birthDate "1950-05-01"))
(check-equal? structuremap (fml->structuremap (ok-value (parse-fml body))))

;; 3. a rule that fails when run is named at its line in the file (line 10: `#lang fml` is line 1)
(check-true (exn:fail? failure) (format "~s" failure))
(when (exn:fail? failure)
  (check-regexp-match #rx"kept[.]map:10:" (exn-message failure))
  (check-regexp-match #rx"born" (exn-message failure)))

;; 5. a map of FHIR's own structures reads its source by FHIR's types, though the program that runs
;; it has loaded none (its reader loads them only while it is built): `uses` of
;; http://hl7.org/fhir/StructureDefinition/Patient was registered as a logical model of that name,
;; and `answer.value.code` of a coded answer answered nothing — fhir-examples' intake pipeline,
;; once its modules were built before it ran.
(define coded-file
  (write! "coded.map"
          (string-append "#lang fml
"
                         "/// url = 'http://example.org/StructureMap/coded'
/// name = 'Coded'

"
                         "uses \"http://hl7.org/fhir/StructureDefinition/QuestionnaireResponse\" as source
"
                         "uses \"http://hl7.org/fhir/StructureDefinition/Patient\" as target

"
                         "group main(source src : QuestionnaireResponse, target tgt : Patient) {
"
                         "  src.item as item where (linkId = 'gender') -> tgt.gender = (item.answer.value.code) \"gender\";
"
                         "}
")))
(build! coded-file)
;; in a process of its own: building it here has loaded FHIR's types into this one
(check-equal?
 (with-output-to-string
   (lambda ()
     (system* (find-executable-path (find-system-path 'exec-file)) "-l" "racket/base" "-l" "json" "-e"
              (format "~s" `(let ([transform (dynamic-require (string->path ,(path->string coded-file)) 'transform)])
                              (write-json
                               (transform (hasheq 'resourceType "QuestionnaireResponse" 'status "completed"
                                                  'item (list (hasheq 'linkId "gender"
                                                                      'answer (list (hasheq 'valueCoding (hasheq 'code "female")))))))))))))
 "{\"gender\":\"female\",\"resourceType\":\"Patient\"}")

(delete-directory/files dir)

;; 6. parsing loads the hand-written tokenizer and parser alone: a map read, one the parser
;; refuses and one with text that is no token — and neither the published grammar nor the
;; published token rules, nor brag's parser or the lexer generator they are built with
(build! (collection-file-path "parser/parse.rkt" "fml"))
(check-equal?
 (in-new-namespace
  (lambda ()
    (define parse-fml (dynamic-require 'fml/parser/parse 'parse-fml))
    (define ok? (dynamic-require 'fhir/result/result 'ok?))
    (define read (parse-fml body))
    (define refused (parse-fml (string-append body "}")))
    (define no-token (parse-fml (string-append body "^")))
    (list (ok? read) (ok? refused) (ok? no-token)
          (filter declared? '("fml/parser/grammar.rkt" "fml/parser/lexer-rules.rkt" "br-parser-tools/cfg-parser.rkt"
                              "br-parser-tools/lex.rkt" "brag/support.rkt")))))
 (list #t #f #f '())
 "a map is read, one refused and one with text that is no token, with the published grammar and token rules, brag's parser and the lexer generator not loaded")

;; 4. positions survive a copy, over every corpus map
(define corpus
  (for/list ([f (in-directory (collection-file-path "tests/vendor" "fml"))]
             #:when (regexp-match? #rx"[.]map$" (path->string f)))
    f))
(define-values (maps places)
  (for/fold ([maps 0] [places 0]) ([f (in-list corpus)])
    (define r (parse-fml (call-with-input-file f port->string) #:source (path->string f)))
    (cond
      [(ok? r)
       (define m (ok-value r))
       (define positions (positions-of m))
       (define copy (fasl->s-exp (s-exp->fasl m)))
       (check-equal? (positions-of copy) '() (path->string f))
       (check-equal? (positions-of (with-positions copy positions)) positions (path->string f))
       (values (add1 maps) (+ places (length positions)))]
      [else (values maps places)])))
(printf "kept positions: ~a places of ~a corpus maps put back onto copies\n" places maps)
(check-true (>= maps 55))
(check-true (>= places 800))
