#lang racket/base

(require racket/list)

(define (read-numbers port)
    (let loop ([lines '()])
        (let ([line (read-line port)])
            (if (eof-object? line)
                lines
                (loop (cons (string->number line) lines))))))

(define (calc-freqs numbers)
    (define freqs (make-hash))
    (for [(n numbers)]
        (hash-update! freqs n add1 0))
    freqs)

(let* ([freqs (calc-freqs (read-numbers (current-input-port)))]
       [freqs-sorted (sort (hash->list freqs) > #:key cdr)]
       [top3 (take freqs-sorted 3)]
       [bottom3 (take-right freqs-sorted 3)])
    (displayln top3)
    (displayln (apply * (map car top3)))
    (displayln bottom3)
    (displayln (apply * (map car bottom3))))
