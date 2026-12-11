; [9] [*9] [/2] [1->9] [oct] [bksp]

(define (button-9 x) (+ 9 (* 10 x)))
(define (button-*9 x) (* 9 x))
(define (button-/2 x) (quotient x 2))
(define (button-1->9 x) (string->number (string-replace (number->string x) "1" "9")))
(define (button-oct x) (string->number (number->string x 8)))
(define (button-bksp x) (quotient x 10))
(define buttons
  (list button-9 button-*9 button-/2 button-1->9 button-oct button-bksp))

(printf "~a~n"
  (apply +
    (remove-duplicates
      (for*/list ([f buttons]
                  [g buttons]
                  [h buttons])
        (f (g (h 0)))))))
