; Exercise 4.57
; Define `can-replace-rule` as a quoted `(rule (can-replace ?person-1 ?person-2) ...)`
; stating that `?person-1` can replace `?person-2` if either they have the same job
; or someone who does `?person-1`'s job can also do `?person-2`'s job, and
; `?person-1` and `?person-2` are not the same person.
; Prerequisites provided: SICP §4.4 query evaluator with Microshaft database (`assert-item!`, `run-query`).

(define can-replace-rule
  '(rule (can-replace ?p1 ?p2)
         (same ?p1 (Nobody))))
