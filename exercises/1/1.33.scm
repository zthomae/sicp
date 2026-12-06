; Exercise 1.33
(define (filtered-accumulate combiner null-value term a next b predicate?)
  (define (iter a result)
    (cond ((> a b) result)
          ((predicate? a) (iter (next a) (combiner result (term a))))
          (else (iter (next a) result))))
  (iter a null-value))

(define (sum-of-prime-squares a b)
  (filtered-accumulate + 0 square a inc b prime?))

(define (product-of-relative-primes n)
  (define (rel-prime? i) (= (gcd i n) 1))
  (filtered-accumulate * 1 identity 1 inc (- n 1) rel-prime?))
