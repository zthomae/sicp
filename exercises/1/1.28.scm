; Exercise 1.28
(define (miller-rabin-expmod base exp m)
  (define (checked-square x)
    (let ((sq (remainder (square x) m)))
      (if (and (not (= x 1))
               (not (= x (- m 1)))
               (= sq 1))
          0
          sq)))
  (cond ((= exp 0) 1)
        ((even? exp) (checked-square (miller-rabin-expmod base (/ exp 2) m)))
        (else (remainder (* base (miller-rabin-expmod base (- exp 1) m)) m))))

(define (miller-rabin-test n a)
  (= (miller-rabin-expmod a (- n 1) n) 1))

(define (miller-rabin-prime? n)
  (define (iter times)
    (cond ((= times 0) true)
          ((miller-rabin-test n (+ 1 (random (- n 1)))) (iter (- times 1)))
          (else false)))
  (cond ((< n 2) false)
        ((= n 2) true)
        (else (iter 20))))
