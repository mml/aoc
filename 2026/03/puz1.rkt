(require racket/trace)
(require racket/generator)

(let ()
  (define grid (make-hasheqv))
  (define W (void))
  (define H (void))

  (define (grid-set! col row val)
    (hash-set! grid (make-rectangular col row) val))

  (define (grid-get r0 c0)
    (hash-ref grid (make-rectangular r0 c0)))

  (define (square? r0 c0 r1 c1)
    (for*/and ([row (list r0 r1)]
               [col (list c0 c1)])
      (eq? #\# (grid-get row col))))

  (define (in-squares n)
    (in-generator #:arity 4
      (for* ([r0 (in-range H)]
             [c0 (in-range W)]
             #:do [(define r1 (+ n r0))
                   (define c1 (+ n c0))]
                #:unless (>= r1 H)
                #:unless (>= c1 W))
        (yield r0 c0 r1 c1))))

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
  (printf "~a~n"
    (for/fold ([sum 0])
              ([n (in-range 1 (min W H))])
      (+ sum
         (for/fold ([sum 0])
                   ([(r0 c0 r1 c1) (in-squares n)])
                   ;(printf "size=~a (~a ~a ~a ~a)?~n" n r0 c0 r1 c1)
                   (+ sum (if (square? r0 c0 r1 c1)
                            (begin
                              ;(printf "~a ~a ~a ~a~n" r0 c0 r1 c1)
                              1)
                            0)))))))
