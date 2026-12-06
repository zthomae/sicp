; Exercise 2.91
; Complete `div-terms` and `div-poly` for univariate polynomial division:
; - `(div-terms L1 L2)` returns `(list quotient-terms remainder-terms)`
; - `(div-poly p1 p2)` returns `(list quotient-poly remainder-poly)` (checking `same-variable?`)
; Prerequisites provided: generic arithmetic + polynomial package (`make-poly`,
; `variable`, `term-list`, `same-variable?`, `make-term`, `order`, `coeff`,
; `adjoin-term`, `the-empty-termlist`, `empty-termlist?`, `first-term`,
; `mul-term-by-all-terms`, `sub-terms`, `div`).

(define (div-terms L1 L2)
  (list (the-empty-termlist) (the-empty-termlist)))

(define (div-poly p1 p2)
  (error "not implemented"))
