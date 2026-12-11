; [5] [*7] [*6] [1->9] [oct] [bksp] [9] [/2] [0->8]

(define seen (mutable-seteq))

(define (button-oct x) (string->number (number->string x 8)))
(define (button-bksp x) (quotient x 10))
(define (button-A A) (lambda (x) (+ A (* 10 x))))
(define (button-*A A) (lambda (x) (* A x)))
(define (button-/A A) (lambda (x) (quotient x A)))
(define (button-A->B A B)
  (lambda (x)
    (string->number (string-replace (number->string x)
                                    (number->string A)
                                    (number->string B)))))

(define buttons
  (list
    (button-A 5)
    (button-*A 7)
    (button-*A 6)
    (button-A->B 1 9)
    button-oct
    button-bksp
    (button-A 9)
    (button-/A 2)
    (button-A->B 0 8)))

(define (ndigits n)
  (string-length (number->string n)))

(define (try-press n0)
  (unless (set-member? seen n0)
    (set-add! seen n0)
    (for ([but (in-list buttons)])
      (let ([n1 (but n0)])
        (when ((ndigits n1) . < . 5)
          (try-press n1))))))

(try-press 0)

(printf "~a~n" (set-count seen))
(printf "~a~n" (for/sum ([n (in-set seen)]) n))
