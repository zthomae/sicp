; Exercise 1.7
(define (good-enough? guess previous-guess)
  (< (/ (abs (- guess previous-guess)) guess) 1e-7))

(define (sqrt-iter x guess previous-guess)
  (if (good-enough? guess previous-guess)
      guess
      (sqrt-iter x (improve guess x) guess)))

(define (sqrt-improved x)
  (sqrt-iter x 1.0 0.0))
