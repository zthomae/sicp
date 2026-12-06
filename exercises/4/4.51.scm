; Exercise 4.51
; Implement a new special form `(permanent-set! <var> <val>)` in the `amb`
; evaluator that is NOT undone upon failure/backtracking.
; Extend `analyze` to handle `permanent-set!`.
; Prerequisites provided: SICP §4.3 `amb` evaluator (`analyze`, `set-variable-value!`, etc.).

(define (permanent-assignment? exp) false)
