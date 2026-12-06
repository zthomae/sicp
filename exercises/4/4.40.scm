; Exercise 4.40
; Define `fast-multiple-dwelling-def` as a quoted `define` expression for the
; `amb` evaluator solving the original multiple-dwelling puzzle efficiently by
; placing `require` constraints as early as possible.
; Return `((baker b) (cooper c) (fletcher f) (miller m) (smith s))`.
; Prerequisites provided: SICP §4.3 `amb` evaluator.

(define fast-multiple-dwelling-def
  '(define (multiple-dwelling)
     (amb)))
