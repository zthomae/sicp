; Exercise 2.88
; Extend the polynomial system to include subtraction of polynomials:
; - Define generic `(negate x)` and install it for `'scheme-number`, `'rational`,
;   `'complex`, and `'polynomial`
; - Install `'sub` for `'(polynomial polynomial)` using `add` and `negate`
; Prerequisites provided: generic arithmetic + polynomial package.

(define (negate x) (apply-generic 'negate x))
