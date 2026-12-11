; [5] [*7] [*6] [1->9] [oct] [bksp] [9] [/2] [0->8]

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

(printf "~a~n"
  (apply +
    (remove-duplicates
      (for*/list ([f buttons]
                  [g buttons]
                  [h buttons])
        (f (g (h 0)))))))
