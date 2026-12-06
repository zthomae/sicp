; Exercise 5.44
; Modify the 4-argument `compile` (with `ct-env`) to open-code 2-argument
; primitive calls (`+`, `-`, `*`, `=`) using `arg1` and `arg2`, EXCEPT when
; the operator is lexically bound (shadowed) in `ct-env` (i.e. `find-variable`
; does not return `'not-found`), in which case compile it as a normal application.
; Prerequisites provided: 4-arg SICP compiler with `ct-env` and `find-variable`.

(define (open-code-prim? exp ct-env) false)
