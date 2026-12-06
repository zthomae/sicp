; Exercise 2.94
; Implement polynomial GCD:
; - `(remainder-terms a b)` using `div-terms`
; - `(gcd-terms a b)` using Euclid's algorithm
; - `(gcd-poly p1 p2)`
; - Generic `(greatest-common-divisor a b)` installed for `'(polynomial polynomial)`
;   (already installed for `'(scheme-number scheme-number)` in prereqs)
; Prerequisites provided: generic arithmetic + polynomial package (`div-terms`, etc.).

(define (greatest-common-divisor a b)
  (apply-generic 'greatest-common-divisor a b))
