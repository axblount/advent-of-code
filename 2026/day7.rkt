#lang racket/base

(require racket/hash
         racket/list
         racket/function
         racket/match
         racket/set)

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
               [s (digraph-sources g)])
        (if (null? s)
            (reverse l) ; done!
            (let ([n (car s)]) ; next node
                (loop (cons n l) ; add to list
                      (append (cdr s)
                              (for/list ([m (digraph-out-neighbors g n)]
                                          #:do [(digraph-remove-edge! g n m)]
                                          #:when (= 0 (digraph-in-degree g m)))
                                  m)))))))

(define (digraph-topo-sort2 g)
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

(for ([line (in-port read-line)])
    (cond
        [(regexp-match #px"([A-Z]+) is at (\\d+),(\\d+)" line)
         => (lambda (m)
                (hash-set! locations
                           (second m)
                           (cons (string->number (third m))
                                 (string->number (fourth m)))))]
        [(regexp-match #px"([A-Z]+) is ([+-]\\d+),([+-]\\d+) from ([A-Z]+)" line)
         => (lambda (m)
                (digraph-add-edge! dep-graph (fifth m) (second m))
                (hash-set! relatives
                           (second m)
                           (list (fifth m)
                                 (string->number (third m))
                                 (string->number (fourth m)))))]
        [(regexp-match #px"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" line)
         => (lambda (m)
                (digraph-add-edge! dep-graph (third m) (second m))
                (digraph-add-edge! dep-graph (fourth m) (second m))
                (hash-set! betweens
                           (second m)
                           (cons (third m) (fourth m))))]))

;(displayln dep-graph)
;(displayln (digraph-sources dep-graph))

(define (mid a b)
    (/ (+ a b) 2))

(for ([n (digraph-topo-sort2 dep-graph)]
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
      [else #f; (printf "not sure how to get ~a\n" n)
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

;; for part 2 we have to go backwards
