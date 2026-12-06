; Exercise 1.27
(define (fermat-all? n)
  (define (iter a)
    (cond ((>= a n) true)
          ((= (expmod a n n) a) (iter (+ a 1)))
          (else false)))
  (iter 1))
