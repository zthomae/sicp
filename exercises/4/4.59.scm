; Exercise 4.59
; Define `meeting-time-rule` as a quoted `(rule (meeting-time ?person ?day-and-time) ...)`
; matching all meetings for `?person`'s division as well as `whole-company` meetings.
; Prerequisites provided: SICP §4.4 query evaluator with Microshaft database.

(define meeting-time-rule
  '(rule (meeting-time ?person ?day-and-time)
         (same ?person (Nobody))))
