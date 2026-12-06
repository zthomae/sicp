; Exercise 4.55
; Write three simple queries for the Microshaft database:
; - `q-supervised-by-ben`: all people supervised by Ben Bitdiddle
; - `q-accounting-jobs`: names and jobs of all people in the accounting division
; - `q-slumerville-addresses`: names and addresses of all people who live in Slumerville
; Prerequisites provided: SICP §4.4 query evaluator with Microshaft database (`run-query`).

(define q-supervised-by-ben '(supervisor ?x (Nobody)))
(define q-accounting-jobs '(job ?x (nobody)))
(define q-slumerville-addresses '(address ?x (Nowhere)))
