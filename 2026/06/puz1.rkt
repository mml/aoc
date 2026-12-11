#!/usr/bin/env racket
#lang racket
(require graph)
(require racket/trace)

(let ()
  (define G (unweighted-graph/undirected '()))

  (define (process-input-line! l)
    (match-let ([(pregexp #px"(\\d+)-(\\d+(?:,\\d+)*)" (list _ src dsts)) l])
      (for ([dst (string-split dsts ",")])
        (add-edge! G src dst))))

  (define (read-graph!)
    (let x ([line (read-line)])
      (unless (eof-object? line)
        (process-input-line! line)
        (read-graph!))))

  (with-input-from-file
    (vector-ref (current-command-line-arguments) 0)
    read-graph!)

  (define (corners)
    (for/list ([v (in-vertices G)]
               #:do [(define nbrs (get-neighbors G v))]
               #:when ((length nbrs) . = . 2))
      v))

  (define (adjacent-corners v)
    (let ([len-alist (for/list ([u (corners)]
                                #:unless (eq? u v))
                       (cons u (length (fewest-vertices-path G u v))))])
      (let ([shortest (apply min (map cdr len-alist))])
        (map car
             (filter (lambda (x) (= (cdr x) shortest)) len-alist)))))

  (define (opposite-side-corners u v)
    (set-subtract (corners) (list u v)))

  (define (midpoint l)
    (let ([len (length l)])
      (let loop ([n (quotient len 2)] [l l])
        (cond
          [(null? l) 'error]
          [(zero? n) (car l)]
          [else (loop (sub1 n) (cdr l))]))))

  (for ([l '(() (1) (1 2) (1 2 3) (1 2 3 4) (1 2 3 4 5))])
    (printf "(midpoint ~a) → ~a~n" l (midpoint l)))

  (let* ([a0 (car (corners))]
         [b0 (car (adjacent-corners a0))])
    (match-let ([(list a1 b1) (opposite-side-corners a0 b0)])
      (let* ([path0 (fewest-vertices-path G a0 b0)]
             [m0 (midpoint path0)]
             [path1 (fewest-vertices-path G a1 b1)]
             [m1 (midpoint path1)]
             [path-center (fewest-vertices-path G m0 m1)]
             [center (midpoint path-center)])
        (printf "center = ~a~n" center))))

  )
