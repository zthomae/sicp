(define (pair-cons a b) (* (expt 2 a) (expt 3 b)))

(define (count-factors n base)
  (define (iter val count)
    (if (= (remainder val base) 0)
        (iter (/ val base) (+ count 1))
        count))
  (iter n 0))

(define (pair-car z) (count-factors z 2))
(define (pair-cdr z) (count-factors z 3))
