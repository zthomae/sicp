; Exercise 1.46
(define (iterative-improve good-enough? improve)
  (define (iter guess)
    (if (good-enough? guess)
        guess
        (iter (improve guess))))
  iter)

(define (sqrt-improve x)
  ((iterative-improve
    (lambda (guess) (< (abs (- (square guess) x)) 0.0001))
    (lambda (guess) (average guess (/ x guess))))
   1.0))

(define (fixed-point-improve f first-guess)
  ((iterative-improve
    (lambda (guess) (< (abs (- guess (f guess))) 0.0001))
    f)
   first-guess))
