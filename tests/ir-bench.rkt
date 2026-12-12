#lang racket/base

;;; ir-bench.rkt — a map's run by the engine and by the map-program's arms, timed alike (not run by
;;; `raco test`):   racket tests/ir-bench.rkt [rounds] [alternations] [arm …]
;;; Each workload of ir-workloads.rkt is run by every arm in turn, the arms alternated
;;; `alternations` times in one process (they meet the same load); a measurement is CPU time outside
;;; collection, the least of `rounds`, each round long enough for the millisecond clock (a case run
;;; again and again: the same map, the run's own preparation reused, as a program that maps resource
;;; after resource has it). Arms: engine, tree, closure (FHIRPath without its passes),
;;; closure+passes (FHIRPath's passes in force), tree/default (the tree with its sites on FHIRPath's
;;; evaluator in force: what staging alone buys, beside closure+passes), tiered (`run-map` as a
;;; program has it by default: the engine for a map's first thousand rules, then the map-program).

(require racket/list racket/format racket/system racket/port
         (only-in (submod "../transform.rkt" internal) engine-run-map)
         (only-in "../transform.rkt" run-map current-map-engine)
         (only-in "../ir.rkt" ir-run-map current-map-arm)
         (only-in fhirpath/ir/optimize current-ir-passes)
         "ir-workloads.rkt")

(define args (vector->list (current-command-line-arguments)))
(define rounds (if (pair? args) (string->number (car args)) 25))
(define alternations (if (> (length args) 1) (string->number (cadr args)) 5))
(define arm-names (if (> (length args) 2) (map string->symbol (cddr args)) '(engine tree closure closure+passes)))

;; cpu : thunk -> ms   CPU time outside collection
(define (cpu thunk)
  (collect-garbage 'minor)
  (define c0 (current-process-milliseconds)) (define g0 (current-gc-milliseconds))
  (thunk)
  (- (- (current-process-milliseconds) c0) (- (current-gc-milliseconds) g0)))

(define (runner arm)
  (case arm
    [(engine) engine-run-map]
    [(tiered) (lambda (m n) (parameterize ([current-map-engine 'tiered]) (run-map m n)))]
    [(tree) (lambda (m n) (parameterize ([current-map-arm 'tree] [current-ir-passes '()]) (ir-run-map m n)))]
    [(tree/default) (lambda (m n) (parameterize ([current-map-arm 'tree/default]) (ir-run-map m n)))]
    [(closure) (lambda (m n) (parameterize ([current-map-arm 'closure] [current-ir-passes '()]) (ir-run-map m n)))]
    [(closure+passes) (lambda (m n) (parameterize ([current-map-arm 'closure]) (ir-run-map m n)))]))

;; per-case : (listof WCase) Natural run -> ms   a case's run, on average over the cases, the least
;; of the rounds; each case run `reps` times in a row
(define (per-case cases reps0 run)
  (for ([c (in-list cases)]) (prepare! c) (run-case c #:run run))
  ;; enough runs for a round of about 80 ms
  (define once (max 0.01 (/ (cpu (lambda () (for* ([c (in-list cases)] [_ (in-range reps0)]) (prepare! c) (run-case c #:run run)))) reps0)))
  (define reps (max 1 (inexact->exact (ceiling (/ 80 once)))))
  (for/fold ([best +inf.0]) ([_ (in-range rounds)])
    (min best (/ (cpu (lambda () (for* ([c (in-list cases)] [_ (in-range reps)]) (prepare! c) (run-case c #:run run))))
                 (* reps (length cases)) 1.0))))

(define sets
  (append (list (list "tutorial (37 cases)" (workload-cases (list-ref workloads 0)) 40)
                (list "matchbox (17 maps)" (workload-cases (list-ref workloads 1)) 40))
          (for*/list ([n '(60 600)] [c (in-list (make-case n))])
            (list (format "~a, ~a items" (wcase-name c) n) (list c) (if (= n 60) 60 6)))))

(define best (make-hash))
(for ([_ (in-range alternations)])
  (for* ([s (in-list sets)] [a (in-list arm-names)])
    (define v (per-case (cadr s) (caddr s) (runner a)))
    (hash-update! best (cons (car s) a) (lambda (x) (min x v)) +inf.0)))
(printf "~a rounds, ~a alternations; load: ~a\n" rounds alternations
        (string-trim (with-output-to-string (lambda () (system "uptime")))))
(require racket/string)
(printf "~a\n" (string-join (cons (~a "workload" #:width 28) (map (lambda (a) (~a a #:width 16 #:align 'right)) arm-names)) ""))
(for ([s (in-list sets)])
  (printf "~a\n" (string-join (cons (~a (car s) #:width 28)
                                    (for/list ([a (in-list arm-names)])
                                      (~a (let ([ms (hash-ref best (cons (car s) a))])
                                            (if (< ms 1) (format "~a µs" (~r (* 1000 ms) #:precision 1)) (format "~a ms" (~r ms #:precision 2))))
                                          #:width 16 #:align 'right)))
                              "")))
