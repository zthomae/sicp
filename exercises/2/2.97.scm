; Exercise 2.97
; Implement polynomial and integer fraction reduction:
; - `(reduce-terms n d)`: returns `(list nn dd)` reduced to lowest terms with
;   integer coefficients
; - `(reduce-poly p1 p2)`: reduces two polynomials in the same variable
; - Generic `(reduce n d)`: installed for both `'(scheme-number scheme-number)`
;   and `'(polynomial polynomial)`
; Prerequisites provided: generic arithmetic + polynomial package (`div-terms`, etc.).

(define (reduce n d) (apply-generic 'reduce n d))
