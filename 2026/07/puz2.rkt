#!/usr/bin/env racket
#lang racket

(require racket/trace)
(provide (all-defined-out))

; Gaussian Elimination using vector-of-vectors and full-on side effects.
;
; Probably has some bugs for a more general case, but it worked well enoug
; for this limited system that had an answer for X.

(define (vector-ref* vec pos . pos*)
  (let ([x (vector-ref vec pos)])
    (cond
      [(null? pos*) x]
      [(vector? x) (apply vector-ref* x pos*)]
      [else
        (error
          'vector-ref*
          "argument dimensionality exceeds vector's by ~v" (length pos*))])))

(define (vector-copy* vec)
  (for/vector #:length (vector-length vec)
              ([x vec])
              (if (vector? x) (vector-copy* x) x)))

(define (vector-length* vec n)
  (if (zero? n) (vector-length vec) (vector-length* (vector-ref vec 0) (sub1 n))))

(define (vector-swap! vec a b)
  (let ([t (vector-ref vec a)])
    (vector-set! vec a (vector-ref vec b))
    (vector-set! vec b t)))

; (define M (vector (vector 1 0 0 0 0 0 0 0 0 -10606-13707i)
;                   (vector -1 1 0 0 0 0 0 0 0 -17+161i)
;                   (vector 0 0 1 -1 0 0 0 0 0 91-60i)
;                   (vector 0 0 0 0 1 0 0 0 0 -10379-13888i)
;                   (vector 0 0 0 0 0 0 1 -1 0 -0+0i)
;                   (vector 0 0 -1 0 0 -1 0 0 2 0)
;                   (vector 0 0 0 0 0 1 0 0 0 -9960-13817i)
;                   (vector 0 -1 0 2 -1 0 0 0 0 0)))

(define (find-pivot M r c)
  (let ([nrows (vector-length M)])
    (let loop ([i r])
      (cond
        [(i . >= . nrows) #f]
        [(zero? (vector-ref* M i c)) (loop (add1 i))]
        [else i]))))

(define (rref M)
  (let ([nrows (vector-length M)]
        [ncols (vector-length* M 1)]
        [M (vector-copy* M)])
    (let-values
      ([(r pivots)
        (for/fold ([r 0]
                   [pivots '()])
                  ([c ncols]
                   #:break (= r nrows))
          (let ([pivot-row (find-pivot M r c)])
            (cond
              [pivot-row
                (vector-swap! M pivot-row r)
                (let ([Mr (vector-ref M r)])
                  (let ([scale (vector-ref Mr c)])
                    (vector-map! (lambda (x)    ; scale pivot to 1
                                   (/ x scale)) Mr))
                  (for ([Mi M] ; clear the column above and below
                        [i (in-naturals)]
                        #:unless (= i r)
                        #:do [(define coeff (vector-ref Mi c))]
                        #:when (not (zero? coeff)))
                    (for ([k Mi]
                          [j (in-naturals)])
                      (vector-set! Mi j
                        (- k (* coeff (vector-ref Mr j)))))))
                (values (add1 r) (cons c pivots))]
              [else
                (values r pivots)])))])
      (values M (reverse pivots) r))))

(define (without l n)
  (cond
    [(null? l) (error 'without "too short")]
    [(zero? n) (cdr l)]
    [else (cons (car l) (without (cdr l) (sub1 n)))]))

(define (solve M names)
  (printf "Names: ~v~n~n" names)
  (let ([n (vector-length names)]
        [sol (make-hasheq)])
    (let-values ([(R pivots rank) (rref M)])
      (for ([r R]) (printf "~v~n" r))
      (printf "Pivots: ~v~n~n" pivots)
      (for ([row R]
            [n (in-naturals)]
            #:when (n . >= . rank)
            #:unless (zero? vector-ref row n))
        (when (andmap zero? (take (vector->list row) n))
          (error 'solve "Inconsistent system")))
      (printf "Free variables: ")
      (for ([name names]
            [i (in-naturals)]
            #:unless (memq i pivots))
        (printf "~v " name))
      (printf "~n~n")

      (for ([name names]
            [i (in-naturals)]
            #:do [(define r (index-of pivots i))]
            #:when r
            #:do [(define row (vector-ref R r))])
        ;(printf "[name ~v] [i ~v]~n" name i)
        ;(printf "r=~v row=~v~n" r row)
        (cond
          [(andmap zero? (drop-right
                           (without (vector->list row) i)
                           1))
           (printf "~v = ~v~n" name (vector-ref row n))]
          [else
            (printf "~v underdetermined~n" name)])))))
