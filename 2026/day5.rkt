#lang racket/base

(require racket/string)
(require racket/set)

(define (make-append digit)
  (lambda (in)
    (+ (* in 10) digit)))

(define (make-mult num)
  (lambda (in)
    (* in num)))

(define (make-div num)
  (lambda (in)
    (quotient in num)))

(define (make-replace a b)
  (lambda (in)
    (let ([s (number->string in)])
      (string->number (string-replace s a b)))))

(define (oct in)
  (string->number (number->string in 8)))

(define (bksp in)
  (quotient in 10))

(define input "[oct] [1->9] [9] [/3] [0->5] [*9] [bksp] [*7] [4]")

;; i hate regex but I don't want to import a parsing library!
(define button-re #rx"\\[(.+?)\\]")

(define button-texts (regexp-match* button-re input #:match-select cadr))

(define buttons
  (for/list ([text button-texts])
    (cond
      [(regexp-match #rx"^[0-9]$" text)
       => (lambda (m)
            (make-append (string->number (car m))))]
      [(regexp-match #rx"^\\*([0-9])$" text)
       => (lambda (m)
            (make-mult (string->number (cadr m))))]
      [(regexp-match #rx"^/([0-9])$" text)
       => (lambda (m)
            (make-div (string->number (cadr m))))]
      [(regexp-match #rx"^([0-9])->([0-9])$" text)
       => (lambda (m)
            (make-replace (cadr m) (caddr m)))]
      [(string=? text "oct") oct]
      [(string=? text "bksp") bksp]
      [else (error "unknown button!" text)])))

(define noop (lambda (x) x))
(define buttons-with-noop (cons noop buttons))
(define noop-only (list noop))

(define possibilities
  (for*/set ([b1 buttons]
             [b2 buttons-with-noop]
             [b3 (if (eq? b2 noop) noop-only buttons-with-noop)])
    (b3 (b2 (b1 0)))))

(displayln (foldl + 0 (set->list possibilities)))

(define all-possibilities
  (let loop ([reached (set 0)]
             [new-states (set 0)])
    ;; apply each button to the states we've just arrived at
    (define new-reached
      (for*/set ([op buttons]
                 [state (in-set new-states)]
                 #:do [(define new-state (op state))]
                 #:when (< new-state 10000))
        new-state))
    ;; subtract our reached states to find the new fresh states
    (let ([new-states (set-subtract new-reached reached)])
      (if (set-empty? new-states)
          reached ; steady-state, we're done
          (loop (set-union new-states reached) new-states)))))

(displayln (foldl + 0 (set->list all-possibilities)))