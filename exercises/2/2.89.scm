; Exercise 2.89
; Implement term-list procedures for **dense** polynomials (where a term list
; like `(1 2 0 3)` represents x^3 + 2x^2 + 3):
; - `the-empty-termlist`
; - `empty-termlist?`
; - `first-term` (returns `(make-term order coeff)`)
; - `rest-terms`
; - `adjoin-term` (pads with zeros if `(order term) > (length term-list)`)
; Prerequisites provided: `make-term`, `order`, `coeff`, `=zero?`, `make-scheme-number`.

(define (the-empty-termlist) '())
(define (empty-termlist? term-list) (null? term-list))
(define (first-term term-list) (error "not implemented"))
(define (rest-terms term-list) (error "not implemented"))
(define (adjoin-term term term-list) (error "not implemented"))
