#lang racket/base

(require racket/port)
(require racket/function)
(require racket/set)
(require racket/list)
(require racket/string)

(define barcodes (port->lines))

(define (n-split n s)
    ;; split to n-size pieces, pad with #\?
    (define l (string-length s))
    (cond
        [(= l n)
         (list s)]
        [(< l n)
         (list (string-append s (make-string (- n l) #\?)))]
        [else
            (cons (substring s 0 n)
                  (n-split n (substring s n)))]))

(define (columns lst)
    ;; essentially transpose the n-size pieces to align every i-th column
    ;; that way we can see if there's a letter that satisfies every i-th position
    (define len (string-length (car lst)))
    (define (pull-column i)
        (map (curryr string-ref i) lst))
    (map pull-column (range len)))

(define (column-solution lst)
    ;; returns the letter that satisfies the list, #f otherwise
    (define solutions (set-remove (list->set lst) #\?))
    (case (set-count solutions)
        [(0) #\?]
        [(1) (set-first solutions)]
        [else #f])) ; multiple letters, no solution

(define (n-solution n s)
    ;; try to find a n-length solution to the barcode s
    (define cs (map column-solution (columns (n-split n s))))
    (if (member #f cs)
        #f
        cs))

(define (solve-barcode s)
    ;; try all possible lengths and return the first one that works
    (for/or [(i (in-range 1 (+ (string-length s) 1)))]
        (n-solution i s)))

(displayln
    (for/sum [(b barcodes)]
        (length (solve-barcode b))))

(displayln (length (solve-barcode (string-join barcodes ""))))
