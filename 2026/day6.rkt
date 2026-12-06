#lang racket/base

(require racket/hash
         racket/match
         racket/set
         racket/string)

(define (hash-first ht pred)
  (car (hash-keys (hash-filter ht pred))))

(define graph (make-hash))

(for ([line (in-port read-line)]
      #:do [(match-define (list from-str tos-str) (string-split (string-trim line) "-"))
            (define from (string->number from-str))
            (define tos (map string->number (string-split tos-str ",")))]
      [to tos])
  (hash-update! graph
                from
                (lambda (s)
                  (set-add s to))
                (set))
  (hash-update! graph
                to
                (lambda (s)
                  (set-add s from))
                (set)))

(define side-length
  (sqrt (length (hash-keys graph))))

;; pick any corner
(define corner
  (hash-first graph (lambda (_ v) (= 2 (set-count v)))))

(define grid (build-vector side-length (lambda (_) (make-vector side-length #f))))

(define (grid-set x y v)
  (vector-set! (vector-ref grid y) x v))

(define (grid-ref x y)
  (vector-ref (vector-ref grid y) x))

(define (show-grid)
  (displayln "---")
  (for* ([j side-length]
         #:do [(newline)]
         [i side-length])
    (printf "~a " (grid-ref i j)))
  (displayln "---"))

(grid-set 0 0 corner)
;(hash-remove! graph corner)

(define placed (mutable-set corner))

;;  fill first column
(for* ([i '(0)]
       [j (in-range 1 side-length)])
  (define prev (grid-ref i (sub1 j)))
  (define prev-conns (hash-ref graph prev))
  (define next
    (for/or ([id (in-set prev-conns)])
      (if (and (not (set-member? placed id))
               (< (set-count (hash-ref graph id)) 4))
          id
          #f)))
  (set-add! placed next)
  (grid-set i j next))

(define mid (quotient side-length 2))

(for* ([i (in-range 1 side-length)]
       [j (in-range 0 side-length)])
  (define left (grid-ref (sub1 i) j))
  (define left-conns (hash-ref graph left))
  (define next-set (set-subtract left-conns placed))
  (unless (= 1 (set-count next-set))
    (error "bad conn"))
  (define next (set-first next-set))
  (when (and (= i mid) (= j mid))
    (printf "mid: ~a\n" next))
  (when (set-member? '(1 2 3 2026) next)
    (printf "~a is at (~a ~a)\n" next i j))
  (set-add! placed next)
  (grid-set i j next))

; I have to confess that I completed part 2 without programming

; part2 information:
; The light with ID 1 goes at coordinates 47,30.
; The light with ID 2 goes at coordinates 29,59.
; The light with ID 3 goes at coordinates 56,35.

; My program output (sorted):
;     mid: 1252
;     1 is at (36 27)
;     2 is at (7 9)
;     3 is at (31 36)
;     2026 is at (26 22)

; the current 1,2,3 y-coords are in the same order as the required 1,2,3 x-coords.
; so they need to be flipped then you can see that the x-coords are all 20 less
; than the required coords. so we have
;
;       (x, y) -> (y + 20, ???)
;
; now we need the y part. clearly nothing is added
; we know the transform is some combination of shift and reflection
; so it must be a subtraction
;
;       (x, y) -> (y + 20, A - x)
;
; A - 36 = 30 => A = 66
; this works for the other coords 66 - 59 = 7, 66 - 35 = 31
; this gives a final transform of
;
;       (x, y) -> (y + 20, 66 - x)
;
; So, (26, 22) -> (22 + 20, 66 - 26) = (42, 40)


; Now, an actual programming solution after reading some strategies:

; Triangulation

(define (coord-of id)
  (for*/or ([i side-length]
            [j side-length])
    (if (= id (grid-ref i j))
        (cons i j)
        #f)))

(define (sqr x) (* x x))
(define (dist a b)
  (sqrt (+ (sqr (- (car a) (car b)))
           (sqr (- (cdr a) (cdr b))))))

(define p1 (coord-of 1))
(define p2 (coord-of 2))
(define p3 (coord-of 3))
(define p2026 (coord-of 2026))

(define (points-in-dist a d)
  (match-define (cons ax ay) a)
  (define di (inexact->exact (ceiling d)))
  (for*/set ([x (in-range (- di) (add1 di))]
             #:do [(define ypos
                     (inexact->exact
                       (round
                         (sqrt (abs (- (sqr d) (sqr x)))))))]
             [y (list ypos (- ypos))])
    (cons (+ ax x) (+ ay y))))

(displayln
  (set-intersect
    (points-in-dist '(47 . 30)
                    (dist p1 p2026))
    (points-in-dist '(29 . 59)
                    (dist p2 p2026))
    (points-in-dist '(56 . 35)
                    (dist p3 p2026))))