#lang racket/base

(define seed "qkbfmvhp")
(define pstart (+ 1e14 1452))
(define plength 16)

(define (string-reverse s)
  (let ([len (string-length s)])
    (build-string
      len
      (lambda (i)
        (string-ref s (- len i 1))))))

(define (brute-pass)
  (let loop ([copy-start 0]
             [copy-length 1]
             [pstart pstart]
             [pass seed])
    (printf "~a\n" pass)
    (cond
      [(>= (string-length pass) (+ pstart plength)) ; password contained
       (substring pass (sub1 pstart) (+ (sub1 pstart) plength))]
      [else
       (loop (add1 copy-start)
             (add1 copy-length)
             pstart
             (string-append
               pass
               (string-reverse (substring pass copy-start (+ copy-start copy-length)))))])))

(define (arith-sum n)
  (/ (* n (add1 n)) 2))

(define (added-on-step i seed-length)
  (let* ([ri (- i seed-length)])
    (floor (/ (sub1 (sqrt (add1 (* 8 ri))))
              2))))

(define seed-len (string-length seed))

(define (get-nth n)
  (cond
    [(< n seed-len) (string-ref seed (inexact->exact n))]
    [else
      ; horrible
      (define step (added-on-step n seed-len))
      (define base (+ seed-len (arith-sum (sub1 step))))
      ; ???
      (define ri (- n base step -1))
      (printf "~a step=~a base=~a x=~a\n" n step base (- step ri -1))
      (get-nth (+ step (- step ri -1)))
      ]))

(println (list->string
  (for/list ([i (in-range pstart (+ pstart plength))])
    (get-nth i))))
