For both parts, I used Perl to parse the input and generate some code or at
least a Scheme-friendly representation.

Part 1 just uses lazy evaluation, basically, and the fact that G and H are
under-determined turns out not to matter.  Here's what [pre.pl](pre.pl) produces:

```racket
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
    (error k "not found"))
  (let loop ([thunks (hash-ref env k)])
    (cond
      [(null? thunks) (error k "no alternatives")]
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
```

Part 2 clearly wouldn't work that way.  At first I tried using logic
programming, running the equations forward and backward, but I couldn't make
progress.  Although I wanted to avoid it, I decided I had to jump in to good
old linear algebra.  The classroom material is still in there, far away.  So it
wasn't too hard conceptually to understand how to produce RREF and then read
out the answers.  But it was a bit challenging to do it in Racket, where
subscripting and comprehensions aren't as succint.  Still, once I leaned on the
for syntax a little more, I got what you see in [puz2.rkt](puz2.rkt).

Here's how it gets used.  Sample output from [pre2.pl](pre2.pl):

```racket
#!/usr/bin/env racket
#lang racket

; 9 variables

(require "puz2.rkt")

(define M
  (vector
    (vector 1 0 0 0 0 0 0 0 0 10606+13707i)
    (vector -1 1 0 0 0 0 0 0 0 +17-161i)
    (vector 0 0 1 -1 0 0 0 0 0 -91+60i)
    (vector 0 0 0 0 1 0 0 0 0 10379+13888i)
    (vector 0 0 0 0 0 0 1 -1 0 +0+0i)
    (vector 0 0 -1 0 0 -1 0 0 2 0)
    (vector 0 0 0 0 0 1 0 0 0 9960+13817i)
    (vector 0 -1 0 2 -1 0 0 0 0 0)
  ))

(define V
  (vector
    'A
    'B
    'C
    'D
    'E
    'F
    'G
    'H
    'SHOVEL
  ))

(solve M V)
```
