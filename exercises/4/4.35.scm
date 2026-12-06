; Exercise 4.35
; Define `an-integer-between-def` as a quoted `define` expression for the `amb`
; evaluator implementing `(an-integer-between low high)` which returns an
; integer `k` with `low <= k <= high` (or fails if `low > high`).
; Prerequisites provided: SICP §4.3 `amb` evaluator (`make-amb-env`, `amb-eval-all`, etc.).

(define an-integer-between-def
  '(define (an-integer-between low high)
     (amb)))
