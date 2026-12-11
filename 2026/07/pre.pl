#!/usr/bin/perl -s

use v5.36;

our $target ||= 'shovel';
our $TARGET = uc $target;

print <<EOT;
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


EOT

while (<>) {
  chomp;
  if (/^([A-Z]+) is at (?:(\d+),(\d+))/) {
    print "(def! $1 (make-rectangular $2 $3))\n";
    next;
  }
  if (/^([A-Z]+) is (?:([+-]\d+),([+-]\d+)) from ([A-Z]+)/) {
    print "(def! $1 (+ (make-rectangular $2 $3) (try-eval '$4)))\n";
    next;
  }
  if (/^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)/) {
    print "(def! $1 (/ (+ (try-eval '$2) (try-eval '$3)) 2))\n";
    next;
  }
  die $_;
}

print <<"EOT";
(let ([$target (try-eval '$TARGET)])
  (printf "~a,~a~n" (real-part $target) (imag-part $target)))
EOT
