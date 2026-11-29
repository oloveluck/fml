#lang racket/base

;;; located.rkt — where a map's nodes were written, as a value apart from the map.
;;;
;;; The parser remembers a rule's, a source's, a target's place by the node's IDENTITY
;;; (fhir/diagnostic `attach-loc!`: a table beside the AST, so the AST stays plain data). A map kept
;;; in a compiled module is a copy, and a copy has no places: a built `#lang fml` module used to
;;; parse its own text again at its first transform, only to have them (and loaded the grammar's
;;; parser to do it). So the places are taken out as data — each node's ordinal in one fixed walk
;;; of the AST, with its loc — and put back onto any equal copy of the map by the same walk.
;;;
;;;   Positions = (listof (cons natural loc))     ; the ordinal of a node, where it was written

(require racket/contract
         (only-in fhir/diagnostic attach-loc! attached-loc loc?))

(provide (contract-out
          ;; positions-of : ast -> Positions   the places the parser attached to the AST's nodes
          [positions-of (-> any/c (listof (cons/c exact-nonnegative-integer? loc?)))]
          ;; with-positions : ast Positions -> ast   the same AST, its nodes at those places
          [with-positions (-> any/c (listof (cons/c exact-nonnegative-integer? loc?)) any/c)]))

;; walk : value natural (value natural -> void) -> natural
;; every node of the value — a pair, a vector, a prefab struct — given to `visit!` with its
;; ordinal: itself first, then its parts from left to right. The next unused ordinal is the answer.
;; (Atoms are no nodes: a place is never a string's or a symbol's.)
(define (walk v n visit!)
  (define (parts xs n) (for/fold ([n n]) ([x xs]) (walk x n visit!)))
  (cond [(pair? v) (visit! v n) (walk (cdr v) (walk (car v) (add1 n) visit!) visit!)]
        [(vector? v) (visit! v n) (parts (in-vector v) (add1 n))]
        [(prefab-struct-key v) (visit! v n) (parts (in-vector (struct->vector v) 1) (add1 n))]
        [else n]))

(define (positions-of ast)
  (define found '())
  (walk ast 0 (lambda (node n)
                (define l (attached-loc node))
                (when l (set! found (cons (cons n l) found)))))
  (reverse found))

(define (with-positions ast positions)
  (define at (for/hasheqv ([p (in-list positions)]) (values (car p) (cdr p))))
  (walk ast 0 (lambda (node n)
                (define l (hash-ref at n #f))
                (when l (attach-loc! node l))))
  ast)

(module+ test
  (require rackunit racket/fasl
           (only-in "parser/parse.rkt" parse-fml)
           (only-in "parser/ast.rkt" fml-map-groups fml-group-rules)
           (only-in fhir/result/result ok-value)
           (only-in fhir/diagnostic loc loc-line))
  (define text (string-append
                "map \"http://x/m\" = \"m\"\n"
                "group g(source src : Patient, target tgt : Patient) {\n"
                "  src.gender as g -> tgt.gender = g \"gender\";\n"
                "  src.name as n where (family.exists()) -> tgt.name as t then {\n"
                "    n.family as f -> t.family = f;\n"
                "  } \"name\";\n"
                "}\n"))
  (define m (ok-value (parse-fml text #:source "m.map")))
  (define positions (positions-of m))
  (check-true (> (length positions) 5))
  ;; a copy (through bytes: no node is the parsed one) has no places until they are put back
  (define copy (fasl->s-exp (s-exp->fasl m)))
  (check-equal? copy m)
  (define (rule-lines a) (for*/list ([g (in-list (fml-map-groups a))] [r (in-list (fml-group-rules g))])
                           (let ([l (attached-loc r)]) (and l (loc-line l)))))
  (check-equal? (rule-lines m) '(3 4))
  (check-equal? (rule-lines copy) '(#f #f))
  (check-eq? (with-positions copy positions) copy)
  (check-equal? (rule-lines copy) '(3 4))
  ;; every place, node for node
  (check-equal? (positions-of copy) positions)
  ;; ordinals: a node first, then its parts from left to right
  (define seen '())
  (check-equal? (walk (list 'a (vector 'b '(c)) "d") 0 (lambda (v n) (set! seen (cons n seen)))) 5)
  (check-equal? (reverse seen) '(0 1 2 3 4)))
