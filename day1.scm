;; guile

(use-modules
    (ice-9 rdelim) ; read-line
    (srfi srfi-1)  ; fold
)

(define numbers
    (let loop ((lines '()))
        (let ((line (read-line)))
            (if (eof-object? line)
                lines
                (loop (cons (string->number line) lines))))))

(define freqs
    (fold (lambda (x acc)
              (let ((p (assv x acc)))
                  (if p
                      (begin (set-cdr! p (+ (cdr p) 1))
                             acc)
                      (cons (cons x 1) acc))))
          '()
          numbers))

(define (print-top n lst)
    (let ((topn (take lst n)))
        (display topn)
        (newline)
        (display (apply * (map car topn)))
        (newline)))

(let ((sorted (sort freqs (lambda (a b) (> (cdr a) (cdr b))))))
    (print-top 3 sorted)
    (print-top 3 (reverse sorted)))
