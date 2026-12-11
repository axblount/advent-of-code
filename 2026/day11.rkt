#lang racket/base

(require
  racket/function
  racket/match
  racket/port
  racket/set
  racket/treelist)

(struct interval (min max) #:transparent)

(define empty-ilist empty-treelist)

(define (ilist-merge ilist)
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
  (for/sum ([i (in-treelist a)])
    (- (cdr i) (car i))))

;; intervals: (cons a b) => [a, b) => [a, b-1]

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

(define (ilist-map ilist f)
  ;; f must be monotonic!
  (ilist-merge
    (for/treelist ([i (in-treelist ilist)])
      (define a (f (car i)))
      (define b (f (cdr i)))
      (if (< a b)
          (cons a b)
          (cons b a)))))

(define (ilist-map-int ilist f)
  (ilist-merge
    (for/fold ([result empty-treelist])
              ([i (in-treelist ilist)])
      (treelist-append result (f i)))))

; (define ilist (ilist-merge (list->treelist '((1 . 3) (35 . 200) (20 . 50) (32 . 100)))))
; (displayln ilist)
; (displayln (ilist-map ilist (curry - 3)))
; (displayln (ilist-map-int ilist (lambda (i) (int< i 47))))

(define input (port->lines))

(define/match (run-forward acc program)
  [(acc '()) acc]
  [(acc (cons instr rest))
   (match instr
     [(regexp #px"^acc = acc \\+ (-?\\d+)$" (list _ xs))
      #:do [(define x (string->number xs))]
      ;(printf "acc + ~a\n" x)
      (run-forward (+ acc x) rest)]
     [(regexp #px"^acc = acc \\+ (-?\\d+) if acc ([<>]) (-?\\d+)$" (list _ xs op ys))
      #:do [(define x (string->number xs))
            (define y (string->number ys))]
      ;(printf "acc + ~a when ~a ~a\n" x op y)
      (cond
        [(string=? op "<")
         (run-forward (if (< acc y) (+ acc x) acc) rest)]
        [(string=? op ">")
         (run-forward (if (> acc y) (+ acc x) acc) rest)])]
     [(regexp #px"^acc = (-?\\d+) - acc$" (list _ xs))
      #:do [(define x (string->number xs))]
      ;(printf "~a - acc\n" x)
      (run-forward (- x acc) rest)]
     [(regexp #px"^acc = (-?\\d+) - acc if acc ([<>]) (-?\\d+)$" (list _ xs op ys))
      #:do [(define x (string->number xs))
            (define y (string->number ys))]
      ;(printf "~a - acc when ~a ~a\n" x op y)
      (cond
        [(string=? op "<")
         (run-forward (if (< acc y) (- x acc) acc) rest)]
        [(string=? op ">")
         (run-forward (if (> acc y) (- x acc) acc) rest)])]
     [else (error 'run "unknown instruction: '~a'" instr)])])

(displayln (run-forward 2026 input))

(define instructions
  (for/vector ([instr input])
    (match instr
     [(regexp #px"^acc = acc \\+ (-?\\d+)$" (list _ xs))
      #:do [(define x (string->number xs))]
      ;(printf "acc + ~a\n" x)
      `(+ acc ,x)]
     [(regexp #px"^acc = acc \\+ (-?\\d+) if acc ([<>]) (-?\\d+)$" (list _ xs op ys))
      #:do [(define x (string->number xs))
            (define y (string->number ys))]
      ;(printf "acc + ~a when ~a ~a\n" x op y)
      `(+ acc ,x if ,op ,y)]
     [(regexp #px"^acc = (-?\\d+) - acc$" (list _ xs))
      #:do [(define x (string->number xs))]
      ;(printf "~a - acc\n" x)
      `(- ,x acc)]
     [(regexp #px"^acc = (-?\\d+) - acc if acc ([<>]) (-?\\d+)$" (list _ xs op ys))
      #:do [(define x (string->number xs))
            (define y (string->number ys))]
      ;(printf "~a - acc when ~a ~a\n" x op y)
      `(- ,x acc if ,op ,y)]
     [else (error 'run "unknown instruction: '~a'" instr)])))

(define (run-backward acc program)
  (run-backward* (treelist (cons acc (add1 acc))) program (sub1 (vector-length program))))

(define (run-backward* acc program i)
  ;; returns set of possible inputs
  ; (printf "in -> ~a\n" acc)
  (if (< i 0)
    acc
    (match (vector-ref program i)
      [`(+ acc ,x)
      (run-backward*
        (ilist-map acc (curryr - x))
        program
        (sub1 i))]
      [`(- ,x acc)
       (run-backward*
         (ilist-map (ilist-map-int acc int-neg) (curry + x))
         program
         (sub1 i))]
      [`(+ acc ,x if ,op ,y)
        ; find possible prev acc
        ; but only include if condition is true
        (define comp (if (string=? op "<") int< int>))
        (define not-comp (if (string=? op "<") int>= int<=))
        (define pass-thru
          (ilist-map-int acc
            (curryr not-comp y)))
        (define prev
          (ilist-map-int
            (ilist-map acc (curryr - x))
            (curryr comp y)))
        ; (printf "~a prev=~a thru=~a\n" (vector-ref program i) prev pass-thru)
        (run-backward*
          (ilist-union pass-thru prev)
          program
          (sub1 i))]
      [`(- ,x acc if ,op ,y)
        ; find possible prev acc
        ; but only include if condition is true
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
        ; (printf "~a prev=~a thru=~a\n" (vector-ref program i) prev pass-thru)
        (run-backward*
          (ilist-union pass-thru prev)
          program
          (sub1 i))]
      ; [`(- ,x acc if ,op ,y)
      ;   ; find possible prev acc
      ;   ; but only include if condition is true
      ;   (define comp (if (string=? op "<") < >))
      ;   (define pass-thru
      ;     (for/set ([a acc]
      ;               #:when (not (comp a y)))
      ;       a))
      ;   (define prev
      ;     (for/set ([a acc]
      ;               #:do [(define olda (- x a))]
      ;               #:when (comp olda y))
      ;       olda))
      ;   ; (printf "~a prev=~a thru=~a\n" (vector-ref program i) prev pass-thru)
      ;   (run-backward*
      ;     (set-union pass-thru prev)
      ;     program
      ;     (sub1 i))]
      [instr (error 'run-backward* "unknown instr: ~a\nacc=~a\n" instr acc)])))

(define part2 (run-backward 2026 instructions))
;(displayln part2)
;(displayln (sort (set->list part2) <))
;(displayln part2)
(displayln (ilist-count part2))
