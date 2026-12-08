#lang racket/base

(define seed "qkbfmvhp")
(define seed-len (string-length seed))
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

(define (added-on-step i)
    ; quadratic forumla solution to n(n+1)/2=i
    (floor (/ (sub1 (sqrt (add1 (* 8 i))))
              2)))

(define (get-nth n)
  ; 0-based
  (cond
    [(< n seed-len) (string-ref seed (inexact->exact n))]
    [else
      ; step when nth char was added, also the base index
      ; for the characters that were added in that step
      (define step (added-on-step (- n seed-len)))
      ; base index for the step when nth was added
      (define base (+ seed-len (arith-sum step)))
      ; nth but relative to the current step
      (define rel-idx (- n base))
      ; (* 2 step) gives the last possible index for characters
      ; added during `step`. (0 -> 0, 1 -> 2, 2 -> 4)
      ; we move backwards from there by rel-idx
      (get-nth (- (* 2 step) rel-idx))]))

; (for ([i 15])
;   (println i)
;   (println (get-nth i)))

(println (list->string
  (for/list ([i (in-range pstart (+ pstart plength))])
    (get-nth i))))


