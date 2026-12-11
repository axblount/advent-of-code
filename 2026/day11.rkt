#lang racket/base

(require
  racket/function
  racket/match
  racket/port
  racket/treelist)

(define empty-ilist empty-treelist)

;; intervals: (cons a b) => [a, b) => [a, b-1]
;; all operations return a treelist of intervals (list monad?!!?!)

(define (int-neg i)
  ;; negate interval
  (define imin (car i))
  (define imax (cdr i))
  (treelist (cons (- 1 imax) (- 1 imin))))

(define (int< i a)
  ;; everything in i that's < a
  (define imin (car i))
  (define imax (cdr i))
  (cond
    [(>= a (sub1 imax)) (treelist i)]
    [(<= a imin) empty-treelist]
    [else (treelist (cons imin a))]))

(define (int<= i a)
  (define imin (car i))
  (define imax (cdr i))
  (cond
    [(>= a (sub1 imax)) (treelist i)]
    [(< a imin) empty-treelist]
    [else (treelist (cons imin (add1 a)))]))

(define (int> i a)
  ;; everything in i that's > a
  (define imin (car i))
  (define imax (cdr i))
  (cond
    [(< a imin) (treelist i)]
    [(>= a imax) empty-treelist]
    [else (treelist (cons (add1 a) imax))]))

(define (int>= i a)
  (define imin (car i))
  (define imax (cdr i))
  (cond
    [(<= a imin) (treelist i)]
    [(>= a imax) empty-treelist]
    [else (treelist (cons a imax))]))

(define (int-merge a b)
  ;; merge intervals a and b if possible
  ;; might return 0, 1, or 2 intervals in a treelist
  ;; assumes amin <= bmin
  (let ([amin (car a)] [amax (cdr a)] [bmin (car b)] [bmax (cdr b)])
    (cond
      [(and (<= amin bmin) (>= amax bmax))
       ;; b contained in a
       (treelist a)]
      [(and (<= bmin amin) (>= bmax amax))
       ;; a contained in b
       (treelist b)]
      [(or (< amax bmin) (< bmax amin))
       ;; disjoint
       (treelist a b)]
      [(>= amax bmin)
       (treelist (cons amin bmax))]
      [(>= bmax amin)
       (treelist (cons bmin amax))]
      [else (error 'int-merge "what?? ~a ~a" a b)])))

;; an ilist is a set of integers
;; they are stored as a sorted list of intervals
;; after every operation, the intervals are merged to create a minimal set.

(define (ilist-singleton x)
  (treelist (cons x (add1 x))))

(define (ilist-merge ilist)
  ;; merge two interval lists to eliminate overlap
  (for/fold ([new-ilist empty-treelist])
            ([int (in-treelist (treelist-sort ilist (lambda (a b) (< (car a) (car b)))))])
    ;;
    (cond
      [(treelist-empty? new-ilist) (treelist int)]
      [(= (car int) (cdr int)) new-ilist] ; skip empty intervals
      [else
       (let ([last (treelist-last new-ilist)])
          (treelist-append (treelist-drop-right new-ilist 1)
                           (int-merge last int)))])))

(define (ilist-union a b)
  (ilist-merge (treelist-append a b)))

(define (ilist-count a)
  ;; number of integers in the ilist
  (for/sum ([i (in-treelist a)])
    (- (cdr i) (car i))))

(define (ilist-map ilist f)
  ;; map a function onto the interval end points.
  ;; f must be monotonic increasing!
  (ilist-merge
    (for/treelist ([i (in-treelist ilist)])
      (define a (f (car i)))
      (define b (f (cdr i)))
      (if (< a b)
          (cons a b)
          (cons b a)))))

(define (ilist-map-int ilist f)
  ;; map a function of *intervals* over the ilist
  ;; f must return a treelist!
  (ilist-merge
    (for/fold ([result empty-treelist])
              ([i (in-treelist ilist)])
      (treelist-append result (f i)))))

(define (run acc program)
  (for/fold ([acc acc])
            ([instr program])
    (run1 acc instr)))

(define (run1 acc instr)
  (match instr
    [`(+ acc ,x)
     (+ acc x)]
    [`(- ,x acc)
     (- x acc)]
    [`(+ acc ,x if ,op ,y)
     (define comp (if (string=? op "<") < >))
     (if (comp acc y)
         (+ acc x)
         acc)]
    [`(- ,x acc if ,op ,y)
     (define comp (if (string=? op "<") < >))
     (if (comp acc y)
         (- x acc)
         acc)]
    [else (error 'run "unknown instruction: '~a'" instr)]))

(define (run-backward acc program)
  (for/fold ([acc (ilist-singleton acc)])
            ([instr (in-vector program (sub1 (vector-length program)) -1 -1)])
    (run-backward1 acc instr)))

(define (run-backward1 acc instr)
  (match instr
    [`(+ acc ,x)
     (ilist-map acc (curryr - x))]
    [`(- ,x acc)
     (ilist-map (ilist-map-int acc int-neg) (curry + x))]
    [`(+ acc ,x if ,op ,y)
     (define comp (if (string=? op "<") int< int>))
     (define not-comp (if (string=? op "<") int>= int<=))
     ; pass through inputs that would not have triggered the `if`
     (define pass-thru
       (ilist-map-int acc
         (curryr not-comp y)))
     ; calculate inputs that would have triggered the `if`
     (define prev
       (ilist-map-int
         (ilist-map acc (curryr - x))
         (curryr comp y)))
     (ilist-union pass-thru prev)]
    [`(- ,x acc if ,op ,y)
     (define comp (if (string=? op "<") int< int>))
     (define not-comp (if (string=? op "<") int>= int<=))
     (define pass-thru
       (ilist-map-int acc
         (curryr not-comp y)))
     (define prev
       (ilist-map-int
         (ilist-map
           (ilist-map-int acc int-neg)
           (curry + x))
         (curryr comp y)))
     (ilist-union pass-thru prev)]
    [instr (error 'run-backward* "unknown instr: ~a\nacc=~a\n" instr acc)]))

(define instructions
  (for/vector ([instr (port->lines)])
    (match instr
     [(regexp #px"^acc = acc \\+ (-?\\d+)$" (list _ xs))
      #:do [(define x (string->number xs))]
      ;(printf "acc + ~a\n" x)
      `(+ acc ,x)]
     [(regexp #px"^acc = acc \\+ (-?\\d+) if acc ([<>]) (-?\\d+)$" (list _ xs op ys))
      #:do [(define x (string->number xs))
            (define y (string->number ys))]
      `(+ acc ,x if ,op ,y)]
     [(regexp #px"^acc = (-?\\d+) - acc$" (list _ xs))
      #:do [(define x (string->number xs))]
      ;(printf "~a - acc\n" x)
      `(- ,x acc)]
     [(regexp #px"^acc = (-?\\d+) - acc if acc ([<>]) (-?\\d+)$" (list _ xs op ys))
      #:do [(define x (string->number xs))
            (define y (string->number ys))]
      `(- ,x acc if ,op ,y)]
     [else (error 'run "unknown instruction: '~a'" instr)])))

(displayln (run 2026 instructions))
(define part2 (run-backward 2026 instructions))
(displayln (ilist-count part2))
