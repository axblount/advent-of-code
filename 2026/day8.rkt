#lang racket/base

(define seed "qkbfmvhp")
; 0-indexed!!!!!!!!!
(define pstart (+ (sub1 1453) 1e14))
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
  ; note: steps and indices are 0-based not 1-based
  ; unlike the problem statement
  (cond
    [(< n seed-len) (string-ref seed (inexact->exact n))]
    [else
      ; step when char was added, also the base index
      ; for the characters that were added in that step
      (define step (added-on-step n seed-len))
      (define step-size (add1 step))
      ; base index for the step when nth was added
      (define base (+ seed-len (arith-sum step)))
      ; index relative to step
      (define rel-idx (- n base))
      ; (printf "n=~a step=~a base=~a rel=~a try=~a\n" n step base rel-idx (+ step (sub1 step-size) (- rel-idx)))
      ; we should get (+ step step-size (- rel-idx) -1)
      ; start at the step index
      ; add the step size - 1 (gets us to the last char added this step)
      ; subtract the index of n relative to it's step.
      ; 0 -> last letter, 
      (get-nth (+ step (sub1 step-size) (- rel-idx)))
      ]))

(println (list->string
  (for/list ([i (in-range pstart (+ pstart plength))])
    (get-nth i))))

; (for ([i 15])
;   (println i)
;   (println (get-nth i)))
