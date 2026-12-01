#lang racket/base

(require racket/list)
(require racket/port)

(define freqs
    (foldl (lambda (line ht)
                (hash-update ht (string->number line) add1 0))
           (make-immutable-hash)
           (port->lines)))

(let* ([freqs-sorted (sort (hash->list freqs) > #:key cdr)]
       [top3 (take freqs-sorted 3)]
       [bottom3 (take-right freqs-sorted 3)])
    (displayln top3)
    (displayln (apply * (map car top3)))
    (displayln bottom3)
    (displayln (apply * (map car bottom3))))
