; Exercise 4.54
; Implement `require` as a special form in the `amb` evaluator (`require?`,
; `require-predicate`, `analyze-require`) and extend `analyze` to dispatch it.
; Prerequisites provided: SICP §4.3 `amb` evaluator (`analyze`, `true?`, etc.).

(define (require? exp) false)
