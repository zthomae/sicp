; Exercise 4.38
; Define `multiple-dwelling-def` as a quoted `define` expression for the `amb`
; evaluator solving the Baker/Cooper/Fletcher/Miller/Smith dwelling puzzle
; WITHOUT the restriction that Smith and Fletcher do not live on adjacent floors.
; Return `((baker b) (cooper c) (fletcher f) (miller m) (smith s))`.
; Prerequisites provided: SICP §4.3 `amb` evaluator (`require`, `distinct?`, `abs`, etc.).

(define multiple-dwelling-def
  '(define (multiple-dwelling)
     (amb)))
