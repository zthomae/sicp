; Exercise 1.38
(define (euler-e k)
  (define (d i)
    (if (= (remainder i 3) 2)
        (* 2 (/ (+ i 1) 3))
        1))
  (+ 2.0 (cont-frac (lambda (i) 1.0) d k)))
