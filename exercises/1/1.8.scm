; Exercise 1.8
(define (good-enough? guess previous-guess)
  (< (/ (abs (- guess previous-guess)) guess) 1e-7))

(define (cube-root-improve guess x)
  (/ (+ (/ x (square guess))
        (* 2 guess))
     3))

(define (root-iter x guess previous-guess improve-fn)
  (if (good-enough? guess previous-guess)
      guess
      (root-iter x (improve-fn guess x) guess improve-fn)))

(define (cube-root x)
  (root-iter x 1.0 0.0 cube-root-improve))
