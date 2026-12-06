; Exercise 2.84
; Modify `apply-generic` to coerce arguments by successive raising along the
; tower `integer -> rational -> real -> complex` using `raise`.
; Prerequisites provided: generic arithmetic with `make-integer`, `make-rational`,
; `make-real`, `make-complex-from-real-imag`, `raise`, `add`, `equ?`.

(define (apply-generic op . args)
  (error "not implemented"))
