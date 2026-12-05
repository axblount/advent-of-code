#lang racket/base

(require racket/list)

(define track (string->list "roygbvroygbv"))
(define sort-order (string->list "rvbgyo"))

(define program (string->list (read-string 10000)))

(define sorted
    (sort program
          <
          #:key (lambda (x) (index-of sort-order x))))

(define current #\r)

(display
    (for/sum ([c (in-list sorted)])
        (let* ([start (index-of track current)]
               [tail (list-tail track (add1 start))]
               [dist (index-of tail c)])
            (set! current c)
            (add1 dist))))
