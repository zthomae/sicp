; Exercise 1.45
(define (nth-root x n)
  (define damps (inexact->exact (floor (/ (log n) (log 2)))))
  (fixed-point ((repeated average-damp damps)
                (lambda (y) (/ x (expt y (- n 1)))))
               1.0))
