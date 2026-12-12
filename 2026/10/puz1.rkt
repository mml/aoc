#!/usr/bin/env racket
#lang racket

(require racket/trace)

;; See also ../../2024/lib/graph.sls

(require data/heap)

(struct node (vertex distance))
(define (node<= a b) (<= (node-distance a) (node-distance b)))

(define ((make-dijkstra neighbors) start)
  (define dist (make-hash (list (cons start 0))))
  (define queue (make-heap node<=))
  (heap-add! queue (node start 0))

  (let loop ()
    (unless (zero? (heap-count queue))
      (match-define (node vertex distance) (heap-min queue))
      (heap-remove-min! queue)
      (unless (> distance (hash-ref dist vertex))
        (for ([nbr (neighbors vertex)])
          (let ([new-distance (add1 distance)])
            (when (new-distance . < . (hash-ref dist nbr +inf.0))
              (hash-set! dist nbr new-distance)
              (heap-add! queue (node nbr new-distance))))))
      (loop)))
  dist)

(define grid (make-hasheqv))
(define Width (void))
(define Height (void))
(define (point row col) (make-rectangular col row))
(define at
  (case-lambda
    [(p) (hash-ref grid p #f)]
    [(row col) (at (make-rectangular col row))]))
(define grid-set!
  (case-lambda
    [(p v) (hash-set! grid p v)]
    [(row col v) (grid-set! (point row col) v)]))

(define (newline) (display #\newline))
(define (row-of p) (imag-part p))
(define (col-of p) (real-part p))
(define N -i)
(define E 1)
(define S +i)
(define W -1)
(define dirs (list N E S W))

(define (read-board!)
  (let loop ([line (read-line)] [row 0])
    (cond
      [(or (eof-object? line)
           (zero? (string-length line)))
       (set! Height row)]
      [else
        (set! Width (string-length line))
        (for ([c (in-string line)]
              [col (in-naturals)])
          (hash-set! grid (point row col) c))
        (loop (read-line) (add1 row))])))

(define (neighbors p) (map (lambda (d) (+ p d)) dirs))
(define (mv-neighbor-contents p)
  (apply values (map at (neighbors p))))
(define (reachable-neighbors p)
  (if (eq? #\# (at p)) '()
    (for/list ([n (neighbors p)]
               #:when (memq (at n) '(#\. #\S)))
      n)))

(define dijkstra (make-dijkstra reachable-neighbors))
(define (fewest-sum)
  (for/sum ([(p c) grid])
    (if (eq? #\@ c)
      (for/sum ([(p2 dist) (dijkstra p)]
                #:do [(define c2 (at p2))])
        (if (eq? #\S c2)
          dist
          0))
      0)))


(let ()
  (define prod 1)

  (let loop ()
    (set! grid (make-hasheqv))
    (set! Height 0)
    (set! Width 0)
    (read-board!)

    (when (positive? Height)
      (set! prod (* prod (fewest-sum)))
      (loop)))
  (printf "Product is ~v~n" prod))
