; Exercise 4.58
; Define `big-shot-rule` as a quoted `(rule (big-shot ?person ?division) ...)`
; stating that a person is a "big shot" in a division if they work in that
; division and have no supervisor who works in that same division.
; Prerequisites provided: SICP §4.4 query evaluator with Microshaft database.

(define big-shot-rule
  '(rule (big-shot ?person ?division)
         (same ?person (Nobody))))
