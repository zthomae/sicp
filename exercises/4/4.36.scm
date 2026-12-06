; Exercise 4.36
; Define `pythagorean-triples-def` as a quoted `define` expression for the `amb`
; evaluator implementing `(a-pythagorean-triple-starting-from low)` that can
; generate arbitrary Pythagorean triples `(i j k)` with `low <= i <= j < k`
; without getting trapped in an infinite search.
; Prerequisites provided: SICP §4.3 `amb` evaluator (`an-integer-starting-from`,
; `require`, etc.).

(define pythagorean-triples-def
  '(define (a-pythagorean-triple-starting-from low)
     (amb)))
