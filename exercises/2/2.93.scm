; Exercise 2.93
; Modify the rational-arithmetic package to use generic operations (`add`, `sub`,
; `mul`, `div`) and omit GCD reduction in `make-rat` so that rational functions
; with polynomial numerators and denominators can be constructed and added.
; Update `make-rational` and install `'add`, `'sub`, `'mul`, `'div` for
; `'(rational rational)`.
; Prerequisites provided: generic arithmetic + polynomial package.

(define (make-rational n d) (error "not implemented"))
