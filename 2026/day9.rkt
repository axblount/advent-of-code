#lang racket/base

(require racket/format
         racket/match
         racket/port
         racket/string
         racket/function)

;; UP DOWN LEFT RIGHT

(define input (list->vector (port->lines)))

(define (print-board board)
  (for ([(line idx) (in-indexed board)])
    (printf "~a\n"
      ; (~r idx #:min-width 4)
      line)))

(define (board-height board)
  (vector-length board))

(define (board-width board)
  (string-length (vector-ref input 0)))

(define (board-ref board i j)
  (if (and (<= 0 i) (< i (board-height board)) (<= 0 j) (< j (board-width board)))
      (string-ref (vector-ref board i) j)
      #\#))

(define (board-set! board i j v)
  (string-set! (vector-ref board i) j v))

(define (neighbors board i j)
  (list
    (board-ref board (sub1 i) j)
    (board-ref board (add1 i) j)
    (board-ref board i (sub1 j))
    (board-ref board i (add1 j))))

; (define (oneof x str)
;   (for/or ([c (in-string str)])
;     (char=? c x)))

(define (look-up c)
  (case c
    [(#\F #\7 #\|) 'forced]
    [(#\L #\J #\- #\#) 'blocked]
    [else 'neutral]))

(define (look-down c)
  (case c
    [(#\J #\L #\|) 'forced]
    [(#\F #\7 #\- #\#) 'blocked]
    [else 'neutral]))

(define (look-left c)
  (case c
    [(#\L #\F #\-) 'forced]
    [(#\7 #\J #\| #\#) 'blocked]
    [else 'neutral]))

(define (look-right c)
  (case c
    [(#\7 #\J #\-) 'forced]
    [(#\L #\F #\| #\#) 'blocked]
    [else 'neutral]))

(define (forcing board i j)
  (list
    (look-up (board-ref board (sub1 i) j))
    (look-down (board-ref board (add1 i) j))
    (look-left (board-ref board i (sub1 j)))
    (look-right (board-ref board i (add1 j)))))

(define (valid-trace board i j)
  (match (forcing board i j)
    ;  u  d  l  r
    [(list 'forced 'forced (not 'forced) (not 'forced)) #\|]
    [(list (not 'blocked) (not 'blocked) 'blocked 'blocked) #\|]
    [(list (not 'forced) (not 'forced) 'forced 'forced ) #\-]
    [(list 'blocked 'blocked (not 'blocked) (not 'blocked)) #\-]
    [(list (not 'forced) 'forced 'forced (not 'forced)) #\7]
    [(list 'blocked (not 'blocked) (not 'blocked) 'blocked) #\7]
    [(list (not 'forced) 'forced (not 'forced) 'forced) #\F]
    [(list 'blocked (not 'blocked) 'blocked (not 'blocked)) #\F]
    [(list 'forced (not 'forced) 'forced (not 'forced)) #\J]
    [(list (not 'blocked) 'blocked (not 'blocked) 'blocked) #\J]
    [(list 'forced (not 'forced) (not 'forced) 'forced) #\L]
    [(list (not 'blocked) 'blocked 'blocked (not 'blocked)) #\L]
    [else #f]))

; (define (blocked nei)
;   (match nei
;     [(list up down left right)
;      (list (oneof up "LJ#-")
;            (oneof down "F7#-")
;            (oneof left "7J#|")
;            (oneof right "FL#|"))]))

; (define (valid-trace board i j)
;   (match (blocked (neighbors board i j))
;     ;       u  d  l  r
;     [(list #t #t #f #f) #\-]
;     [(list #f #f #t #t) #\|]
;     [(list #t #f #t #f) #\F]
;     [(list #f #t #f #t) #\J]
;     [(list #t #f #f #t) #\7]
;     [(list #f #t #t #f) #\L]
;     [else
;      ; (error 'valid-trace "no valid trace for neighbors ~a" neighbors)
;      #f]))

(define (board-fill! board)
  (let loop ()
    (define changed #f)
    (for* ([i (board-height board)]
           [j (board-width board)]
           #:do [(define c (board-ref input i j))]
           #:when (char=? c #\.)
           #:do [(define trace (valid-trace input i j))])
      ; (printf "~a ~a ~a\n" i j (valid-trace input i j))
      (when trace
        (set! changed #t)
        (board-set! input i j trace)))
    (when changed (loop))))

(define trace-costs
  (hash #\| 2
        #\- 3
        #\F 5
        #\7 7
        #\L 11
        #\J 13
        #\. 0
        #\# 0))

(define (board-cost board)
  (for*/sum ([i (board-height board)]
             [j (board-width board)])
    (* (+ 1 i (* j 1000))
       (hash-ref trace-costs (board-ref board i j)))))

;(print-board input)
(board-fill! input)
;(print-board input)
(println (board-cost input))
