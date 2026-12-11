#lang racket/base

;;; ir-test.rkt — the map-program's back ends held to the engine (ir-harness.rkt) over the corpora:
;;; every tutorial map over every source of its step, every matchbox map over every matchbox source,
;;; every map of HL7's structure-mapping tests over every source of theirs; and generated maps
;;; (ir-generate.rkt). Every program verified; every outcome — the result, an error's message, kind
;;; and place, the empty targets recorded, the log, what was read of the source — the same.

(require rackunit racket/list
         fhir/ir/harness
         "ir-harness.rkt" "ir-generate.rkt")

(define corpus (corpus-cases))
;; the published pairs, and each with its source changed in one way (the tutorial's: its sources are
;; small; the others' a sample, every 7th)
(define cases (append corpus
                      (changed-cases (filter (lambda (c) (regexp-match? #rx"^step" (mcase-name c))) corpus))
                      (let ([more (changed-cases (filter (lambda (c) (not (regexp-match? #rx"^step" (mcase-name c)))) corpus))])
                        (for/list ([c (in-list more)] [i (in-naturals)] #:when (zero? (modulo i 7))) c))))
(define report (map-report cases))
(unless (report-ok? report) (displayln (report-text report #:show 5)))
(check-true (report-ok? report))
(check-true (> (length cases) 1000))
;; errors are among the outcomes compared (a check that fails, a rule's errors, a call of no group)
(define outcomes (for/list ([c (in-list cases)]) (car (run-arm 'engine c))))
(check-true (> (count (lambda (o) (eq? (car o) 'diagnostic)) outcomes) 50))
(check-true (> (count (lambda (o) (eq? (car o) 'value)) outcomes) 300))
(printf "ir-test: ~a corpus cases on ~a arms, the same outcome; ~a of them an error at a place\n"
        (length cases) (length arms) (count (lambda (o) (eq? (car o) 'diagnostic)) outcomes))

;; generated maps (ir-generate.rkt): a fixed seed, every arm, and what they reached
(define generated (generated-cases 7 1500))
(define greport (map-report generated))
(unless (report-ok? greport) (displayln (report-text greport #:show 5)))
(check-true (report-ok? greport))
(check-true (> (length generated) 1450))
(define gout (for/list ([c (in-list generated)]) (run-arm 'engine c)))
(check-true (> (count (lambda (o) (eq? (car (car o)) 'value)) gout) 400))
(check-true (> (count (lambda (o) (pair? (cadr o))) gout) 100))       ; targets recorded as empty
(check-true (> (count (lambda (o) (pair? (caddr o))) gout) 5))        ; a log said something
(check-true (> (count (lambda (o) (pair? (cadddr o))) gout) 100))     ; the run read values the read left out
(printf "ir-test: ~a generated maps on ~a arms, the same outcome\n" (length generated) (length arms))
