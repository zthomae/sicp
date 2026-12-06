; Exercise 2.51
; Define `below` in two ways:
; - `below-direct`: analogous to `beside` using `transform-painter`
; - `below-rot`: in terms of `beside` and rotation operations (`rotate90`, etc.)
; Prerequisites provided: `transform-painter`, `make-vect`, `beside`, `rotate90`.

(define (below-direct painter1 painter2) painter1)
(define (below-rot painter1 painter2) painter1)
