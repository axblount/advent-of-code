#lang racket/base

(require racket/hash
         racket/function
         racket/match
         racket/set
         racket/vector)

(define locations (make-hash))
(define betweens (make-hash))
(define relatives (make-hash))

(struct digraph (in-edges out-edges) #:transparent)

(define (make-digraph)
  (digraph (make-hash) (make-hash)))

(define (digraph-add-node! g node)
  (hash-update! (digraph-in-edges g) node identity (set))
  (hash-update! (digraph-out-edges g) node identity (set)))

(define (digraph-add-edge! g a b)
  (digraph-add-node! g a)
  (digraph-add-node! g b)
  (hash-update! (digraph-in-edges g) b (curryr set-add a))
  (hash-update! (digraph-out-edges g) a (curryr set-add b)))

(define (digraph-remove-edge! g a b)
  (hash-update! (digraph-in-edges g) b (curryr set-remove a))
  (hash-update! (digraph-out-edges g) a (curryr set-remove b)))

(define (digraph-out-neighbors g a)
  (hash-ref (digraph-out-edges g) a))

(define (digraph-in-neighbors g a)
  (hash-ref (digraph-in-edges g) a))

(define (digraph-in-degree g a)
  (set-count (hash-ref (digraph-in-edges g) a)))

(define (digraph-sources g)
  ;; list of all nodes without in edges
  (hash-keys (hash-filter-values (digraph-in-edges g) set-empty?)))

(define (digraph-topo-sort g)
  (let loop ([l '()]
             [visited (set)]
             [to-visit (list->set (digraph-sources g))])
    (if (set-empty? to-visit)
        (reverse l)
        (let* ([n (set-first to-visit)]
               [visited (set-add visited n)])
          (loop (cons n l)
                visited
                (set-union (set-remove to-visit n)
                           (for/set ([m (digraph-out-neighbors g n)]
                                     #:when (set-empty? (set-subtract (digraph-in-neighbors g m) visited)))
                             m)))))))

(define dep-graph (make-digraph))
; an edge from A to B means that B depends on A

(define all-vars (mutable-set))

(define x-equations '())
(define y-equations '())

(for ([line (in-port read-line)])
  (cond
    [(regexp-match #px"([A-Z]+) is at (\\d+),(\\d+)" line)
     => (match-lambda
          [(list _ a xstr ystr)
           #:do [(define x (string->number xstr))
                 (define y (string->number ystr))]
           (set! x-equations
                 (cons (list a '= x)
                       x-equations))
           (set! y-equations
                 (cons (list a '= y)
                       y-equations))
           (set-add! all-vars a)
           (hash-set! locations
                      a
                      (cons x y))])]
    [(regexp-match #px"([A-Z]+) is ([+-]\\d+),([+-]\\d+) from ([A-Z]+)" line)
     => (match-lambda
          [(list _ a xstr ystr b)
           #:do [(define x (string->number xstr))
                 (define y (string->number ystr))]
           (set! x-equations
                 (cons (list a '= b '+ x)
                       x-equations))
           (set! y-equations
                 (cons (list a '= b '+ y)
                       y-equations))
           (set-union! all-vars (set a b))
           (digraph-add-edge! dep-graph b a)
           (hash-set! relatives
                      a
                      (list b x y))])]
    [(regexp-match #px"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" line)
     => (match-lambda
          [(list _ a b c)
           (set! x-equations
                 (cons (list a '= b 'mid c)
                       x-equations))
           (set! y-equations
                 (cons (list a '= b 'mid c)
                       y-equations))
           (set-union! all-vars (set a b c))
           (digraph-add-edge! dep-graph b a)
           (digraph-add-edge! dep-graph c a)
           (hash-set! betweens
                      a
                      (cons b c))])]))

;(displayln dep-graph)
;(displayln (digraph-sources dep-graph))

(define (mid a b)
  (/ (+ a b) 2))

(for ([n (digraph-topo-sort dep-graph)]
      #:unless (hash-has-key? locations n))
  (cond
    [(hash-ref relatives n #f)
     => (match-lambda
          [(list m x y)
           #:when (hash-has-key? locations m)
           (match-let ([(cons mx my) (hash-ref locations m)])
             (hash-set! locations n (cons (+ mx x) (+ my y))))]
          [_ #f])]
    [(hash-ref betweens n #f)
     => (match-lambda
          [(cons a b)
           #:when (hash-has-key? locations a)
           #:when (hash-has-key? locations b)
           (match-let ([(cons ax ay) (hash-ref locations a)]
                       [(cons bx by) (hash-ref locations b)])
             (hash-set! locations n (cons (mid ax bx) (mid ay by))))]
          [_ #f])]
    [else #f ; (printf "not sure how to get ~a\n" n)
     ]))

(let loop ([s (set "X")])
  (let* ([next (set-first s)]
         [rest (set-remove s next)]
         [more (digraph-in-neighbors dep-graph next)]
         [s (set-union rest more)])
    (displayln next)
    (unless (set-empty? s)
      (loop s))))

(printf "SHOVEL at ~a\n" (hash-ref locations "SHOVEL"))

(define var-count (set-count all-vars))
; (printf "var count: ~a\n" var-count)

(define sorted-vars
  (list->vector
    (sort (set->list all-vars)
          <
          #:key (lambda (x)
                  (cond
                    [(string=? x "X") 100]
                    [(string=? x "SHOVEL") 50]
                    [else 1])))))

(define (var-index name)
  (vector-member name sorted-vars))

(define (create-matrix equations)
  (for/vector ([eqn equations])
    (define row (make-vector (add1 var-count) 0))
    (match eqn
      [(list a '= (? number? x))
       (vector-set! row (var-index a) 1)
       (vector-set! row var-count x)]
      [(list a '= b '+ (? number? x))
       (vector-set! row (var-index a) 1)
       (vector-set! row (var-index b) -1)
       (vector-set! row var-count x)]
      [(list a '= b 'mid c)
       (vector-set! row (var-index a) 1)
       (vector-set! row (var-index b) -1/2)
       (vector-set! row (var-index c) -1/2)])
    row))

(define x-matrix (create-matrix x-equations))
(define y-matrix (create-matrix y-equations))

(require "utils/linalg.rkt")

(fgauss! x-matrix)
(fgauss! y-matrix)

(define xx-eqn (vector-take-right (vector-ref x-matrix (sub1 (length x-equations))) 2))
(define xy-eqn (vector-take-right (vector-ref y-matrix (sub1 (length x-equations))) 2))

(printf "X at ~a,~a\n"
        (/ (vector-ref xx-eqn 1) (vector-ref xx-eqn 0))
        (/ (vector-ref xy-eqn 1) (vector-ref xy-eqn 0)))

;; for part 2 we have to go backwards
