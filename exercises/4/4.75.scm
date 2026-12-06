; Exercise 4.75
; Implement the `unique` special form `(unique <query>)` for the query evaluator:
; define `(uniquely-asserted contents frame-stream)` that succeeds for a frame
; iff evaluating `<query>` produces a stream with **exactly one** frame, and
; install it via `(put 'unique 'qeval uniquely-asserted)`.
; Prerequisites provided: SICP §4.4 query evaluator with Microshaft database.

(define (uniquely-asserted contents frame-stream)
  the-empty-stream)
