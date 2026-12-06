; Exercise 4.56
; Write three compound queries for the Microshaft database:
; - `q-ben-supervised-and-addr`: names of all people supervised by Ben Bitdiddle,
;   together with their addresses
; - `q-less-than-ben-salary`: all people whose salary is less than Ben Bitdiddle's,
;   together with their salary and Ben Bitdiddle's salary
; - `q-non-computer-supervisors`: all people supervised by someone who is NOT in
;   the computer division, together with the supervisor's name and job
; Prerequisites provided: SICP §4.4 query evaluator with Microshaft database.

(define q-ben-supervised-and-addr '(and (supervisor ?x (Nobody))))
(define q-less-than-ben-salary '(and (salary ?x 0)))
(define q-non-computer-supervisors '(and (supervisor ?x (Nobody))))
