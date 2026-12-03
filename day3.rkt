#lang racket/base

(define land
    (for/vector ([line (in-port read-line)])
        (apply vector (map (lambda(x) (eq? x #\#)) (string->list line)))))

(define width (vector-length (vector-ref land 0)))
(define height (vector-length land))

(define (vector2-ref v c)
    (let ([x (real-part c)]
          [y (imag-part c)])
    ; just return false for out of bounds
    (if (or (< x 0) (< y 0) (>= y (vector-length v)) (>= x (vector-length (vector-ref v 0))))
        #f
        (vector-ref (vector-ref v y) x))))

(display
(for/sum ([y (- height 1)]
          #:when #t
          [x (- width 1)]
          #:do [(define p1 (make-rectangular x y))]
          #:when (vector2-ref land p1)
          [dx (in-range 0 (- width x))]
          #:when #t
          ;; use this for part1: #:when (= 0 dx)
          [dy (in-range 1 (- height y))]
          #:when (or (> dx 0) (> dy 0))
          #:do [(define d1 (make-rectangular dx dy))
                (define p2 (+ p1 d1))]
          #:when (vector2-ref land p2)
          #:do [(define d2 (* d1 0-1i))
                (define p3 (+ p2 d2))]
          #:when (vector2-ref land p3)
          #:do [(define d3 (* d2 0-1i))
                (define p4 (+ p3 d3))]
          #:when (vector2-ref land p4)
          )
    1)
)
