; Exercise 1.10
; Ackermann's function: fill in #:todo with the value of each expression.
; Do not change the expressions themselves.

(check-output (define (A x y)
                (cond ((= y 0) 0)
                      ((= x 0) (* 2 y))
                      ((= y 1) 2)
                      (else (A (- x 1) (A x (- y 1))))))
              #:no-output)
(check-output (A 1 10) 1024)
(check-output (A 2 4) 65536)
(check-output (A 3 3) 65536)
