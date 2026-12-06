; Exercise 4.50
; Implement a new special form `ramb` (random-order `amb`) in the `amb` evaluator:
; define `ramb?`, `analyze-ramb`, and extend `analyze` to dispatch `ramb`.
; `ramb` must try all choices (without duplicates) in random order so that
; backtracking still explores every choice.
; Prerequisites provided: SICP §4.3 `amb` evaluator (`analyze`, `ambeval`, `random`, etc.).

(define (ramb? exp) false)
