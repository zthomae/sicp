; Exercise 2.85
; Implement `project` (installed via `put` for `'complex`, `'real`, `'rational`)
; and `(drop x)` that simplifies a tower object as far down as possible without
; losing information (stopping when `(not (equ? (raise (project x)) x))` or at `'integer`).
; Prerequisites provided: generic arithmetic with `make-integer`, `make-rational`,
; `make-real`, `make-complex-from-real-imag`, `raise`, `equ?`, `real-part`, `numer`, `denom`.

(define (project x) (apply-generic 'project x))
(define (drop x) x)
