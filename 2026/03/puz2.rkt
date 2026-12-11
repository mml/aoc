(require racket/trace)
(require racket/generator)

(let ()
  (define debug? #f)
  (define (assert x) (void))
  (define grid (make-hasheqv))
  (define W (void))
  (define H (void))

  (define (in-grid? p)
    (and (0 . <= . (real-part p))
         ((real-part p) . < . H)
         (0 . <= . (imag-part p))
         ((imag-part p) . < . W)))


  (define (grid-set! col row val)
    (hash-set! grid (make-rectangular col row) val))

  (define (grid-get r0 c0)
    (hash-ref grid (make-rectangular r0 c0)))

  (define (at p)
    (hash-ref grid p))

  (define (square? r0 c0 r1 c1)
    (for*/and ([row (list r0 r1)]
               [col (list c0 c1)])
      (eq? #\# (grid-get row col))))

  (define (rotated-square? p0 p1 p2 p3)
    (when debug?
      (assert (and
                (= (magnitude (- p1 p0))
                   (magnitude (- p2 p1))
                   (magnitude (- p3 p2))
                   (magnitude (- p0 p3)))
                (= (magnitude (- p0 p2))
                   (magnitude (- p3 p1))))))
    (andmap (lambda (x) (eq? #\# (at x))) (list p0 p1 p2 p3)))

  (define (in-squares n)
    (in-generator #:arity 4
      (for* ([r0 (in-range H)]
             [c0 (in-range W)]
             #:do [(define r1 (+ n r0))
                   (define c1 (+ n c0))]
                #:unless (>= r1 H)
                #:unless (>= c1 W))
        (yield r0 c0 r1 c1))))

  (define (in-rotated-squares n)
    (in-generator #:arity 4
      (for* ([r0 (in-range H)]
             [c0 (in-range W)]
             [dr (in-inclusive-range 0 (sub1 n))]
             #:do [(define dc (- n dr))
                   (define delta (make-rectangular dr dc))
                   (define p0 (make-rectangular r0 c0))]
             #:when (in-grid? p0)
             #:do [(define p1 (+ p0 delta))]
             #:when (in-grid? p1)
             #:do [(define p2 (+ p1 (* delta +i)))]
             #:when (in-grid? p2)
             #:do [(define p3 (+ p2 (* delta +i +i)))]
             #:when (in-grid? p3))
        (yield p0 p1 p2 p3))))

  (define (read-grid!)
    (let line ([row 0])
      (let ([c (peek-char)])
        (if (or (eof-object? c) (eq? #\newline c))
          (set! H row)
          (let loop ([col 0] [c (read-char)])
            (cond
              [(or (eof-object? c)
                   (eq? #\newline c))
               (set! W col)
               (line (add1 row))]
              [else
                (grid-set! col row c)
                (loop (add1 col) (read-char))]))))))

  (with-input-from-file
    (vector-ref (current-command-line-arguments) 0)
    read-grid!)
  (printf "~n~a~n"
    (for/fold ([sum 0])
              ([n (in-range 1 (min W H))])
      (printf "size=~a\r" n)
      (+ sum
         (for/fold ([sum 0])
                   ([(p0 p1 p2 p3) (in-rotated-squares n)])
                   ;(printf "size=~a (~a ~a ~a ~a)?~n" n p0 p1 p2 p3)
                   (+ sum (if (rotated-square? p0 p1 p2 p3)
                            (begin
                              ;(printf "~a ~a ~a ~a~n" p0 p1 p2 p3)
                              1)
                            0)))))))
