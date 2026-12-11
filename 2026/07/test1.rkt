#!/usr/bin/env racket
#lang racket

(define env (make-hasheq))
(define (add-def! k v)
  (if (hash-has-key? env k)
    (hash-set! env k (cons v (hash-ref env k)))
    (hash-set! env k (list v))))
(define-syntax-rule
  (def! k body ...)
  (add-def! 'k (lambda () body ...)))

(define (try-eval k)
  (unless (hash-has-key? env k)
    (error 'k "not found"))
  (let loop ([thunks (hash-ref env k)])
    (cond
      [(null? thunks) (error 'k "no alternatives")]
      [(null? (cdr thunks)) ((car thunks))]
      [else
        (with-handlers
          ([exn:fail? (lambda (e) (loop (cdr thunks)))])
          ((car thunks)))])))


(def! A (make-rectangular 10606 13707))
(def! B (+ (make-rectangular +17 -161) (try-eval 'A)))
(def! C (+ (make-rectangular -91 +60) (try-eval 'D)))
(def! E (make-rectangular 10379 13888))
(def! G (+ (make-rectangular +0 -0) (try-eval 'H)))
(def! SHOVEL (/ (+ (try-eval 'F) (try-eval 'C)) 2))
(def! F (make-rectangular 9960 13817))
(def! D (/ (+ (try-eval 'E) (try-eval 'B)) 2))
(let ([shovel (try-eval 'SHOVEL)])
  (printf "~a,~a~n" (real-part shovel) (imag-part shovel)))
