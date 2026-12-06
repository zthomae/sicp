; Exercise 5.38
; Implement open-coding for primitive operations `+`, `-`, `*`, and `=` in the
; SICP compiler:
; - `spread-arguments`: takes a 2-element operand list and returns a list of
;   two instruction sequences compiling the first operand into `arg1` and the
;   second into `arg2` (preserving `arg1` when compiling the second).
; - Update `compile` to open-code 2-argument calls to `+`, `-`, `*`, `=` directly
;   using `(assign <target> (op <prim>) (reg arg1) (reg arg2))`.
; Prerequisites provided: SICP §5.5 compiler (`compile`, `make-instruction-sequence`,
; `preserving`, `end-with-linkage`, `statements`, etc.).

(define (spread-arguments operands)
  (error "not implemented"))
