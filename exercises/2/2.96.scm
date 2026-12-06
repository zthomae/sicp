; Exercise 2.96
; Implement:
; - `(pseudoremainder-terms a b)`: multiplies `a` by the integerizing factor
;   `c^(1 + O1 - O2)` before dividing by `b` and taking the remainder
; - `(gcd-terms a b)`: uses `pseudoremainder-terms` and divides out the integer
;   GCD of all coefficients in the resulting term list
; Prerequisites provided: generic arithmetic + polynomial package (`div-terms`, etc.).

(define (pseudoremainder-terms a b) (error "not implemented"))
(define (gcd-terms a b) (error "not implemented"))
