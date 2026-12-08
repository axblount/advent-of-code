#lang racket/base

(require racket/vector
         racket/list)

(provide (all-defined-out))

(define (matrix-rows m)
  (vector-length m))

(define (matrix-cols m)
  (vector-length (vector-ref m 0)))

(define (matrix-ref m i j)
  (vector-ref (vector-ref m j) i))

(define (matrix-row-swap! m x y)
  (unless (= x y)
    (define temp (vector-ref m x))
    (vector-set! m x (vector-ref m y))
    (vector-set! m y temp)))

(define (vector-add u v)
  (vector-map + u v))

(define (vector-mult v a)
  (vector-map (lambda (x) (* x a)) v))

(define (matrix-row-mult! m x a)
  (vector-set! m x
               (vector-mult (vector-ref m x) a)))

(define (matrix-row-mult-add! m j1 j2 a)
  ; row j1 <- row j1 + a * row j2
  (let ([rowj1 (vector-ref m j1)]
        [rowj2 (vector-ref m j2)])
    (vector-set! m j1 (vector-add rowj1 (vector-mult rowj2 a)))))

(define (matrix-non-zero-row m i)
  (for/or ([(row idx) (in-indexed m)])
    (if (> (vector-ref row i) 0)
        idx
        #f)))

(define (fgauss! mat)
  (define (ref i j) (vector-ref (vector-ref mat i) j))
  (define (set i j v) (vector-set! (vector-ref mat i) j v))
  (define m (matrix-rows mat))
  (define n (matrix-cols mat))
  (let loop ([h 0]
             [k 0])
    (when (and (< h m) (< k n))
      (define imax
        (argmax
          (lambda (i)
            (abs (ref i k)))
          (range h m)))
      (cond
        [(= 0 (ref imax k))
         (loop h (add1 k))]
        [else
         (matrix-row-swap! mat h imax)
         (for ([i (in-range (add1 h) m)])
           (define f (/ (ref i k) (ref h k)))
           (set i k 0)
           (for ([j (in-range (add1 k) n)])
             (set i j (- (ref i j) (* f (ref h j))))))
         (loop (add1 h) (add1 k))]))))

(define test
  (vector
    (vector 1 2 -2 -1)
    (vector 3 -2 -4 3)
    (vector 4 0 -2 -2)
    (vector -1 -1 2 0)))
(fgauss! test)
(displayln test)

(define test2
  (vector
    (vector 1 3 1 9)
    (vector 1 1 -1 1)
    (vector 3 11 5 35)))
(fgauss! test2)
(displayln test2)