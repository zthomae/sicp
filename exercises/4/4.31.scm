; Exercise 4.31
; Extend the lazy evaluator (`mc-apply` / `force-it` / thunk helpers) to support
; explicit parameter annotations:
; - `x` -> strict (evaluated eagerly)
; - `(x lazy)` -> delayed without memoization
; - `(x lazy-memo)` -> delayed with memoization
; Prerequisites provided: SICP §4.2 lazy evaluator (`mc-eval`, `actual-value`,
; `setup-environment`, `delay-it`, `force-it`, etc.).

(define (mc-apply procedure arguments env)
  (error "not implemented"))
