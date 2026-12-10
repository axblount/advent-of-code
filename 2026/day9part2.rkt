#lang racket/base

;; Abandon hope all ye who enter here.

(require racket/format
         racket/list
         racket/match
         racket/port
         racket/string
         racket/function
         racket/set)

;; UP DOWN LEFT RIGHT

(define input (list->vector (port->lines)))

(define (all-same lst)
  (cond
    [(null? lst) #f]
    [else
      (let ([x (car lst)])
        (if (for/and ([y (cdr lst)])
              (equal? x y))
            x
            #f))]))

(define (prettify-char c)
(case c
        [(#\L) #\└]
        [(#\J) #\┘]
        [(#\F) #\┌]
        [(#\7) #\┐]
        [(#\-) #\─]
        [(#\|) #\│]
        [else c]))
(define (prettify str)
  (build-string
    (string-length str)
    (lambda (i)
     (let ([c (string-ref str i)])
      (case c
        [(#\L) #\└]
        [(#\J) #\┘]
        [(#\F) #\┌]
        [(#\7) #\┐]
        [(#\-) #\─]
        [(#\|) #\│]
        [else c])))))

(define (print-board board)
  (for ([(line idx) (in-indexed board)])
    (printf "~a\n"
      ; (~r idx #:min-width 4)
      (prettify line))))

(define (print-region board i j radius)
  (for [(ii (in-range (- i radius) (+ i radius)))
        #:do [(newline)]
        (jj (in-range (- j radius) (+ j radius)))]
    (if (and (= i ii) (= j jj))
        (display #\X)
        (display (prettify-char (board-ref board ii jj))))))

(define (board-height board)
  (vector-length board))

(define (board-width board)
  (string-length (vector-ref input 0)))

(define (board-total-traces board)
  (for*/sum ([i (board-height board)]
             [j (board-width board)]
             #:unless (char=? #\# (board-ref board i j)))
    1))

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

(define (required-trace forces)
  (define block-count (count (curry eq? 'blocked) forces))
  (define force-count (count (curry eq? 'forced) forces))
  (cond
    [(or (= 2 block-count) (= 2 force-count))
     ;; exactly 2 forces or blocks mean we can detemine the trace
     (match forces
       ;  u  d  l  r
       [(list 'forced 'forced _ _) #\|]
       [(list _ _ 'blocked 'blocked) #\|]
       [(list _ _ 'forced 'forced ) #\-]
       [(list 'blocked 'blocked _ _) #\-]
       [(list _ 'forced 'forced _) #\7]
       [(list 'blocked _ _ 'blocked) #\7]
       [(list _ 'forced _ 'forced) #\F]
       [(list 'blocked _ 'blocked _) #\F]
       [(list 'forced _ 'forced _) #\J]
       [(list _ 'blocked _ 'blocked) #\J]
       [(list 'forced _ _ 'forced) #\L]
       [(list _ 'blocked 'blocked _) #\L])]
    [else
     (trace-options forces)]))

(define (required-trace-set forces)
  (let ([traces (required-trace forces)])
    (if (char? traces)
      (set traces)
      traces)))

(define (trace-options forces)
  (define r (mutable-set #\- #\| #\F #\7 #\J #\L))
  (match-let ([(list up down left right) forces])
    ;; forces add options
    (when (eq? up 'forced)
      (set-intersect! r (set #\J #\L #\|)))
    (when (eq? down 'forced)
      (set-intersect! r (set #\F #\7 #\|)))
    (when (eq? left 'forced)
      (set-intersect! r (set #\7 #\J #\-)))
    (when (eq? right 'forced)
      (set-intersect! r (set #\F #\L #\-)))
    ;; blocks remove options
    (when (eq? up 'blocked)
      (set-subtract! r (set #\J #\L #\|)))
    (when (eq? down 'blocked)
      (set-subtract! r (set #\F #\7 #\|)))
    (when (eq? left 'blocked)
      (set-subtract! r (set #\7 #\J #\-)))
    (when (eq? right 'blocked)
      (set-subtract! r (set #\F #\L #\-))))
  r)

(define (board-fill! board)
  (define any-changes #f)
  (let loop ()
    (define changed #f)
    (for* ([i (board-height board)]
           [j (board-width board)]
           #:do [(define c (board-ref input i j))]
           #:when (char=? c #\.)
           #:do [(define trace (required-trace (forcing input i j)))]
           #:when (char? trace))
      ; (printf "~a ~a ~a\n" i j (valid-trace input i j))
      (set! changed #t)
      (set! any-changes #t)
      (board-set! input i j trace))
    (when changed (loop)))
  any-changes)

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

(define (calculate-options board)
  (for*/hash ([i (board-height board)]
              [j (board-width board)]
              #:do [(define x (board-ref board i j))]
              #:when (char=? x #\.))
    (values (cons i j) (required-trace (forcing board i j)))))

(define (solve board i j moving options visited choices)
  (define ij (cons i j))
  (define new-visited (set-add visited ij))
  (define c (board-ref board i j))
  (define ijopts (hash-ref options ij (set c)))
  (cond
    [(set-member? visited ij)
     ;; either we're back at the start and done, or we crossed our own path
     (if (= (set-count new-visited)
            (board-total-traces board))
         choices
         (begin
           ;(printf "backtracking from ~a\n" ij)
           #f))]
    [(not (member c '(#\. #\#)))
     ;; fixed trace
     (let-values ([(i j moving) (move board i j moving)])
       (solve board i j moving options new-visited choices))]
    [else
     ;(printf "entering ~a opts=~a\n" ij ijopts)
     (for/or ([trace (in-set ijopts)])
       ; (printf "moving ~a into ~a and trying ~a\n" moving ij trace)
       (define new-choices (hash-set choices ij trace))
       (match/values (values trace moving)
         [(#\- 'left)
          (solve board i (sub1 j) 'left options new-visited new-choices)]
         [(#\- 'right)
          (solve board i (add1 j) 'right options new-visited new-choices)]
         [(#\| 'up)
          (solve board (sub1 i) j 'up options new-visited new-choices)]
         [(#\| 'down)
          (solve board (add1 i) j 'down options new-visited new-choices)]
         [(#\F 'up)
          (solve board i (add1 j) 'right options new-visited new-choices)]
         [(#\F 'left)
          (solve board (add1 i) j 'down options new-visited new-choices)]
         [(#\7 'up)
          (solve board i (sub1 j) 'left options new-visited new-choices)]
         [(#\7 'right)
          (solve board (add1 i) j 'down options new-visited new-choices)]
         [(#\J 'down)
          (solve board i (sub1 j) 'left options new-visited new-choices)]
         [(#\J 'right)
          (solve board (sub1 i) j 'up options new-visited new-choices)]
         [(#\L 'down)
          (solve board i (add1 j) 'right options new-visited new-choices)]
         [(#\L 'left)
          (solve board (sub1 i) j 'up options new-visited new-choices)]
         [(trace moving)
          ; (error 'solve "bad move ~a ~a" trace moving)
          #f]))]))

(define (move board i j dir)
  ;; move off of i,j after entering moving in direction dir
  (match/values (values (board-ref board i j) dir)
    [(#\- 'left)
     (values i (sub1 j) 'left)]
    [(#\- 'right)
     (values i (add1 j) 'right)]
    [(#\| 'up)
     (values (sub1 i) j 'up)]
    [(#\| 'down)
     (values (add1 i) j 'down)]
    [(#\F 'up)
     (values i (add1 j) 'right)]
    [(#\F 'left)
     (values (add1 i) j 'down)]
    [(#\7 'up)
     (values i (sub1 j) 'left)]
    [(#\7 'right)
     (values (add1 i) j 'down)]
    [(#\J 'down)
     (values i (sub1 j) 'left)]
    [(#\J 'right)
     (values (sub1 i) j 'up)]
    [(#\L 'down)
     (values i (add1 j) 'right)]
    [(#\L 'left)
     (values (sub1 i) j 'up)]
    [(#\. _)
     (values i j 'end)]))

(define (on-loop? board i j)
  (define c (board-ref board i j))
  (define starti i)
  (define startj j)
  (define start-dir
    (hash-ref (hash #\- 'right #\| 'up #\F 'up #\7 'up #\J 'down #\L 'down)
              c))
  (let loop ([i i]
             [j j]
             [dir start-dir])
    (match/values (move board i j dir)
      [(_ _ 'end) #f]
      [(i j dir)
       #:when (and (= i starti) (= j startj))
       #t]
      [(i j dir) (loop i j dir)])))

(define (board-fill-horiz-pairs! board)
  (define changed #f)
  (for* ([i (board-height input)]
         [j (board-width input)]
         #:do [(define j2 (add1 j))
               (define c (board-ref board i j))
               (define cn (board-ref board i j2))]
         #:when (and (eq? c #\.) (eq? cn #\.)))
    (define possible (mutable-set))
    (for* ([ct (required-trace-set (forcing board i j))]
           #:do [(board-set! board i j ct)]
           [cnt (required-trace-set (forcing board i j2))]
           #:do [(board-set! board i j2 cnt)]
           #:when (and (board-trace-valid? board i j) (board-trace-valid? board i j2)))
        (set-add! possible (list ct cnt)))
    (board-set! board i j #\.)
    (board-set! board i j2 #\.)
    ;; if there wwas only on possible set of traces, place it
    ;; otherwise revert
    (cond
      ; [(set-empty? possible)
      ;  (print-board board)
      ;  (flush-output)
      ;  (error 'horiz "invalid board state ~a,~a" i j)]
      [(>= 2 (set-count possible))
       ;; if all solutions share a trace, place it.
       (for ([s 2]
             [ii (list i i)]
             [jj (list j j2)])
         (define opts (set-map possible (curryr list-ref s)))
         (define o (all-same opts))
         (board-set! board ii jj (or o #\.))
         (unless (or (not o) (board-trace-valid? board i j))
           (print-region board i j 5)
           (error 'horiz "bad placement ~a at ~a,~a" possible i j)))]
      [(= 1 (set-count possible))
       (set! changed #t)
       (let ([traces (set-first possible)])
         (board-set! board i j (car traces))
         (board-set! board i j2 (cadr traces)))]
      [else
       (board-set! board i j #\.)
       (board-set! board i j2 #\.)]))
  changed)

(define (board-fill-vert-pairs! board)
  (define changed #f)
  (for* ([i (board-height input)]
         [j (board-width input)]
         #:do [(define i2 (add1 i))
               (define c (board-ref board i j))
               (define cn (board-ref board i2 j))]
         #:when (and (eq? c #\.) (eq? cn #\.)))
    (define possible (mutable-set))
    (for* ([ct (required-trace-set (forcing board i j))]
           #:do [(board-set! board i j ct)]
           [cnt (required-trace-set (forcing board i2 j))]
           #:do [(board-set! board i2 j cnt)]
           #:when (and (board-trace-valid? board i j)
                       (board-trace-valid? board i2 j)))
        (set-add! possible (list ct cnt)))
    (board-set! board i j #\.)
    (board-set! board i2 j #\.)
    ;; if there was only one possible set of traces, place it
    ;; otherwise revert
    (cond
      [(set-empty? possible)
       (error "invalid board state")]
      [(= 1 (set-count possible))
       (set! changed #t)
       (let ([traces (set-first possible)])
         (board-set! board i j (car traces))
         (board-set! board i2 j (cadr traces)))]
      [(>= 2 (set-count possible))
       ;; if all solutions share a trace, place it.
       (for ([s 2]
             [i (list i i2)]
             [j (list j j)])
         (define opts (set-map possible (curryr list-ref s)))
         (define o (all-same opts))
         (board-set! board i j (or o #\.))
         (unless (or (not o) (board-trace-valid? board i j))
           (error 'vert "bad placement ~a at ~a,~a" possible i j)))]
      [else
       (board-set! board i j #\.)
       (board-set! board i2 j #\.)]))
  changed)

(define (board-fill-squares! board)
  (define changed #f)
  (for* ([i (board-height input)]
         [j (board-width input)]
         #:do [(define i2 (add1 i))
               (define j2 (add1 j))
               (define c1 (board-ref board i j))
               (define c2 (board-ref board i j2))
               (define c3 (board-ref board i2 j2))
               (define c4 (board-ref board i2 j))]
         #:when (and (eq? c1 #\.) (eq? c2 #\.) (eq? c3 #\.) (eq? c4 #\.)))
    (define possible (mutable-set))
    (for* ([ct1 (required-trace-set (forcing board i j))]
           #:do [(board-set! board i j ct1)]
           [ct2 (required-trace-set (forcing board i j2))]
           #:do [(board-set! board i j2 ct2)]
           [ct3 (required-trace-set (forcing board i2 j2))]
           #:do [(board-set! board i2 j2 ct3)]
           [ct4 (required-trace-set (forcing board i2 j))]
           #:do [(board-set! board i2 j ct4)])
      (unless (or (on-loop? board i j)
                  (on-loop? board i j2)
                  (on-loop? board i2 j2)
                  (on-loop? board i2 j))
        (set-add! possible (list ct1 ct2 ct3 ct4))))
    (board-set! board i j #\.)
    (board-set! board i j2 #\.)
    (board-set! board i2 j2 #\.)
    (board-set! board i2 j #\.)
    ;; if there was only one possible set of traces, place it
    ;; otherwise revert
    (cond
      [(= 1 (set-count possible))
       (set! changed #t)
       (let ([traces (set-first possible)])
         (board-set! board i j (car traces))
         (board-set! board i j2 (cadr traces))
         (board-set! board i2 j2 (caddr traces))
         (board-set! board i2 j (cadddr traces)))]
      ; [(>= 2 (set-count possible))
      ;  ;; if all solutions share a trace, place it.
      ;  (for ([s 4]
      ;        [i (list i i i2 i2)]
      ;        [j (list j j2 j2 j)])
      ;    (define opts (set-map possible (curryr list-ref s)))
      ;    (define o (all-same opts))
      ;    (when o (printf "~a works at ~a,~a\n" o i j))
      ;    (board-set! board i j (or o #\.)))]
      [else
       (board-set! board i j #\.)
       (board-set! board i j2 #\.)
       (board-set! board i2 j2 #\.)
       (board-set! board i2 j #\.)]))
  changed)

(define (board-rect-empty? board i j h w)
  (for*/and ([x (in-range i (+ i h))]
             [y (in-range j (+ j w))])
    (eq? #\. (board-ref board x y))))

; (define (largest-empty-rect board i j)
;   (for*/last ([sie (in-range 2 )]))
;   (for*/last ([h (in-range 2 (board-height board))]
;               [w (in-range 2 (board-width board))]
;               #:break (not (board-rect-empty? board i j h w)))
;     (cons h w)))

(define (board-trace-valid? board i j)
  (if (eq? (board-ref board i j) #\.)
      #t
      (not (or (eq? (board-ref board i j) #\.)
              (on-loop? board i j)
              (set-empty? (required-trace-set (forcing board i j)))))))

; (define (board-fill-region! board i j h w)
;   (define empty-traces
;     (for*/hash ([ii (in-range i (+ i h))]
;                 [jj (in-range j (+ j w))]
;                 #:when (eq? #\. (board-ref board ii jj)))
;       (values (cons ii jj) (required-trace-set board ii jj))))
;   )

(define (board-fill-3x2! board)
  (define changed #f)
  (for* ([i (board-height input)]
         [j (board-width input)]
         #:when (board-rect-empty? board i j 3 2)
         #:do [(define i2 (add1 i))
               (define j2 (add1 j))
               (define i3 (add1 i2))
               (define c1 (board-ref board i j))
               (define c2 (board-ref board i j2))
               (define c3 (board-ref board i2 j2))
               (define c4 (board-ref board i2 j))
               (define c5 (board-ref board i3 j))
               (define c6 (board-ref board i3 j2))])
    (define possible (mutable-set))
    (for* ([ct1 (required-trace-set (forcing board i j))]
           #:do [(board-set! board i j ct1)]
           [ct2 (required-trace-set (forcing board i j2))]
           #:do [(board-set! board i j2 ct2)]
           [ct3 (required-trace-set (forcing board i2 j2))]
           #:do [(board-set! board i2 j2 ct3)]
           [ct4 (required-trace-set (forcing board i2 j))]
           #:do [(board-set! board i2 j ct4)]
           [ct5 (required-trace-set (forcing board i3 j))]
           #:do [(board-set! board i3 j ct5)]
           [ct6 (required-trace-set (forcing board i3 j2))]
           #:do [(board-set! board i3 j2 ct6)]
           #:when (and (board-trace-valid? board i j)
                       (board-trace-valid? board i j2)
                       (board-trace-valid? board i2 j2)
                       (board-trace-valid? board i2 j)
                       (board-trace-valid? board i3 j)
                       (board-trace-valid? board i3 j2)))
      (set-add! possible (list ct1 ct2 ct3 ct4 ct5 ct6)))
    (board-set! board i j #\.)
    (board-set! board i j2 #\.)
    (board-set! board i2 j2 #\.)
    (board-set! board i2 j #\.)
    (board-set! board i3 j #\.)
    (board-set! board i3 j2 #\.)
    ;; if there was only one possible set of traces, place it
    ;; otherwise revert
    (cond
      [(= 1 (set-count possible))
       (set! changed #t)
       (match-let ([(list c1 c2 c3 c4 c5 c6) (set-first possible)])
         (board-set! board i j c1)
         (board-set! board i j2 c2)
         (board-set! board i2 j2 c3)
         (board-set! board i2 j c4)
         (board-set! board i3 j c5)
         (board-set! board i3 j2 c6))]
      [(>= 2 (set-count possible))
       ;; if all solutions share a trace, place it.
       (for ([s 6]
             [i (list i i i2 i2 i3 i3)]
             [j (list j j2 j2 j j j2)])
         (define opts (set-map possible (curryr list-ref s)))
         (define o (all-same opts))
         ; (when o (printf "~a works at ~a,~a\n" o i j))
         (board-set! board i j (or o #\.))
         (unless (or (not o) (board-trace-valid? board i j))
           (error 'f3x2 "bad placement ~a at ~a,~a" possible i j)))]
      [else
       (board-set! board i j #\.)
       (board-set! board i j2 #\.)
       (board-set! board i2 j2 #\.)
       (board-set! board i2 j #\.)
       (board-set! board i3 j #\.)
       (board-set! board i3 j2 #\.)]))
  changed)

(define (board-fill-2x3! board)
  (define changed #f)
  (for* ([i (board-height input)]
         [j (board-width input)]
         #:when (board-rect-empty? board i j 2 3)
         #:do [(define i2 (add1 i))
               (define j2 (add1 j))
               (define j3 (add1 j2))
               (define c1 (board-ref board i j))
               (define c2 (board-ref board i j2))
               (define c3 (board-ref board i2 j2))
               (define c4 (board-ref board i2 j))
               (define c5 (board-ref board i j3))
               (define c6 (board-ref board i2 j3))])
    (define possible (mutable-set))
    (for* ([ct1 (required-trace-set (forcing board i j))]
           #:do [(board-set! board i j ct1)]
           [ct2 (required-trace-set (forcing board i j2))]
           #:do [(board-set! board i j2 ct2)]
           [ct3 (required-trace-set (forcing board i2 j2))]
           #:do [(board-set! board i2 j2 ct3)]
           [ct4 (required-trace-set (forcing board i2 j))]
           #:do [(board-set! board i2 j ct4)]
           [ct5 (required-trace-set (forcing board i j3))]
           #:do [(board-set! board i j3 ct5)]
           [ct6 (required-trace-set (forcing board i2 j3))]
           #:do [(board-set! board i2 j3 ct6)])
      (unless (or (on-loop? board i j)
                  (on-loop? board i j2)
                  (on-loop? board i2 j2)
                  (on-loop? board i2 j)
                  (on-loop? board i j3)
                  (on-loop? board i2 j3))
        (set-add! possible (list ct1 ct2 ct3 ct4 ct5 ct6))))
    ;; if there was only one possible set of traces, place it
    ;; otherwise revert
    (cond
      [(= 1 (set-count possible))
       (set! changed #t)
       (match-let ([(list c1 c2 c3 c4 c5 c6) (set-first possible)])
         (board-set! board i j c1)
         (board-set! board i j2 c2)
         (board-set! board i2 j2 c3)
         (board-set! board i2 j c4)
         (board-set! board i j3 c5)
         (board-set! board i2 j3 c6))]
      [(>= 2 (set-count possible))
       ;; if all solutions share a trace, place it.
       (for ([s 6]
             [i (list i i i2 i2 i i2)]
             [j (list j j2 j2 j j3 j3)])
         (define opts (set-map possible (curryr list-ref s)))
         (define o (all-same opts))
         (when o (printf "~a works at ~a,~a\n" o i j))
         (board-set! board i j (or o #\.)))]
      [else
       (board-set! board i j #\.)
       (board-set! board i j2 #\.)
       (board-set! board i2 j2 #\.)
       (board-set! board i2 j #\.)
       (board-set! board i j3 #\.)
       (board-set! board i2 j3 #\.)]))
  changed)

(print-board input)
(board-fill! input)
(print-board input)
(println (board-cost input))
;(println (required-trace (forcing input 1 1)))
;(define options (calculate-options input))
; (define solution (solve input 0 0 'up options (set) (hash)))

(let loop ([n 0])
  (when (or (board-fill! input)
            (board-fill-horiz-pairs! input)
            ;(board-fill-squares! input)
            ;(board-fill-3x2! input)
            (board-fill-vert-pairs! input)
            (board-fill-squares! input)
            ;(board-fill-2x3! input)
            )
    (printf "run ~a complete\n" n)
    (loop (add1 n))))
(let loop ([n 0])
  (when (or (board-fill! input)
            ;(board-fill-horiz-pairs! input)
            (board-fill-squares! input)
            ;(board-fill-3x2! input)
            ;(board-fill-vert-pairs! input)
            ;(board-fill-squares! input)
            ;(board-fill-2x3! input)
            )
    (printf "run ~a complete\n" n)
    (loop (add1 n))))
(board-fill! input)
(print-board input)


;; finish solution with brute search
; (define options (calculate-options input))
; (define solution (solve input 0 0 'up options (set) (hash)))
; (displayln solution)

; (for ([(k v) (in-hash solution)])
;   (board-set! input (car k) (cdr k) v))

(displayln (board-cost input))

; (println "-----------------------------")
; (board-fill! input)
; (board-fill-horiz-pairs! input)
; (board-fill-vert-pairs! input)
; (board-fill-3x2! input)
; (print-board input)

;; IDEA: strand ids
; pick a trace that doesn't have an id assigned
; give it and each trace connected to it an id
; increment the id
; repeat

; (define (create-strand-ids board)
;   (build-vector
;     (vector-length board)
;     (lambda (i)
;       (build-vector
;         (string-length (vector-ref board 0))
;         (lambda (j)
;           0)))))

; (define strand-ids (create-strand-ids input))
; (define next-id 1)

; (for ([i (board-height input)]
;       [j (board-width input)]
;       ;; no id assigned
;       #:when (= 0 (vector-ref (vector-ref strand-ids i) j))
;       #:do [(define c (board-ref input i j))]
;       #:unless (or (eq? c #\.) (eq? c #\#)))
;   (define start-dir
;     (hash-ref (hash #\- 'right #\| 'up #\F 'up #\7 'up #\J 'down #\L 'down)
;               c))
;   (let loop ([i i] [j j] [dir start-dir])
;     (vector-set! (vector-ref strand-ids i) j next-id)
;     (match/values (move input i j dir)
;       [(_ _ 'end) #f]
;       [(i j dir) (loop i j dir)]))
;   (set! next-id (add1 next-id)))

; (displayln strand-ids)

; (for ([(k v) solution])
;   (board-set! input (car k) (cdr k) v))
; (print-board input)
; (println (board-cost input))
