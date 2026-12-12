#!/usr/bin/env racket
#lang racket

(require racket/trace)

; # is an obstruction; no traces can pass through this tile.
; . is a damaged trace. A trace clearly was supposed to be here, but
;   you can't tell what shape it needs to be.
; | is a vertical trace.  It connects to the tiles above and below it.
; - is a horizontal trace. It connects to its left and right.
;
; F connects to the tile below it and the tile to the right.
; 7 connects to the tile below it and the tile to the left.
; L connects to the tile above it and the tile to the right.
; J connects to the tile above it and the tile to the left.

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

(define (neighbors p) (map (lambda (d) (+ p d)) dirs))
(define (mv-neighbor-contents p)
  (apply values (map at (neighbors p))))

(define (read-board!)
  (let loop ([row 0] [col 0] [c (read-char)])
    (cond
      [(eof-object? c)
       (set! Height row)
       (void)]
      [(eq? #\newline c)
       (set! Width col)
       (loop (add1 row) 0 (read-char))]
      [else
        (hash-set! grid (make-rectangular col row) c)
        (loop row (add1 col) (read-char))])))

(define (show)
  (for ([r Height])
    (for ([c Width])
      (display (at r c)))
    (newline)))

(define trace-N #b0001)
(define trace-E #b0010)
(define trace-S #b0100)
(define trace-W #b1000)

(define (must p)
  (let-values ([(nn en sn wn) (mv-neighbor-contents p)])
    (+
      (if (memq nn '(#\| #\F #\7)) trace-N 0)
      (if (memq sn '(#\| #\L #\J)) trace-S 0)
      (if (memq en '(#\- #\J #\7)) trace-E 0)
      (if (memq wn '(#\- #\F #\L)) trace-W 0))))

(define (can p)
  (let-values ([(nn en sn wn) (mv-neighbor-contents p)])
    (+
      (if (memq nn '(#\.)) trace-N 0)
      (if (memq sn '(#\.)) trace-S 0)
      (if (memq en '(#\.)) trace-E 0)
      (if (memq wn '(#\.)) trace-W 0))))

(define (shape mask)
  (case mask
    [(#b0011) #\L] ; N|E
    [(#b0101) #\|] ; N|S
    [(#b1001) #\J] ; N|W
    [(#b0110) #\F] ; E|S
    [(#b1010) #\-] ; E|W
    [(#b1100) #\7] ; S|W
    [else #f]))

(define (base-print-time c)
  (case c
    [(#\|) 2]
    [(#\-) 3]
    [(#\F) 5]
    [(#\7) 7]
    [(#\L) 11]
    [(#\J) 13]
    [else 0]))

(define (print-time row col c)
  (* (base-print-time c)
     (+ 1 row (* 1000 col))))

(define (fill-in!)
  (for/sum ([(p c) grid]
            #:when (eq? #\. c)
            #:do [(define mask (must p))])
    (let* ([sh (shape mask)]
           [sh (or sh (shape (bitwise-ior mask (can p))))])
      (if sh
        (begin
          (grid-set! p sh)
          1)
        0))))

(let ()
  (with-input-from-file
    (vector-ref (current-command-line-arguments) 0)
    read-board!)
  (show)

  (let loop ([n (fill-in!)])
    (unless (zero? n)
      (newline)
      (printf "~v changed~n" n)
      (show)
      (loop (fill-in!))))

  (printf "~v usec~n" (for/sum ([(p c) grid])
                        (print-time (row-of p) (col-of p) c))))
