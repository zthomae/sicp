; Exercise 1.16
(define (fast-expt-iter b n)
  (define (iter a base exp)
    (cond ((= exp 0) a)
          ((even? exp) (iter a (square base) (/ exp 2)))
          (else (iter (* a base) base (- exp 1)))))
  (iter 1 b n))
