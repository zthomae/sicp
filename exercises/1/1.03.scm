; Exercise 1.3
; Define a procedure `sum-of-largest-squares` that takes three numbers
; as arguments and returns the sum of the squares of the two larger numbers.
; The helper procedure `square` is provided as a prerequisite.

(define (sum-of-largest-squares a b c)
  (define two-largest
    (cond
      ((and (<= a b) (<= a c)) (cons b c))
      ((and (<= b a) (<= b c)) (cons a c))
      ((and (<= c a) (<= c b)) (cons a b))))
  (+ (square (car two-largest)) (square (cdr two-largest))))
