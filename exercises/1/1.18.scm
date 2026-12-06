; Exercise 1.18
(define (fast-mult-iter a b)
  (define (iter acc x y)
    (cond ((= y 0) acc)
          ((even? y) (iter acc (double x) (halve y)))
          (else (iter (+ acc x) x (- y 1)))))
  (iter 0 a b))
