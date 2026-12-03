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
(for*/sum ([y (- height 1)]
           [x (- width 1)]
           [dx (in-range 0 (- width x))]
           ; uncomment for part 1
           ;#:when (= 0 dx)
           [dy (in-range 1 (- height y))]
           #:when (or (> dx 0) (> dy 0))
           #:when (vector2-ref land (make-rectangular x y)))
    (let* ([p1 (make-rectangular x y)]
           [d1 (make-rectangular dx dy)]
           [p2 (+ p1 d1)]
           [d2 (* d1 0-1i)]
           [p3 (+ p2 d2)]
           [d3 (* d2 0-1i)]
           [p4 (+ p3 d3)])
        #;(printf "~a ~a ~a ~a ~a\n" p1 p2 p3 p4 (and (vector2-ref land p1)
                  (vector2-ref land p2)
                  (vector2-ref land p3)
                  (vector2-ref land p4)))
        (if (and (vector2-ref land p1)
                 (vector2-ref land p2)
                 (vector2-ref land p3)
                 (vector2-ref land p4))
            1
            0)
        ))
)
