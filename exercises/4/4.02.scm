; Exercise 4.2 (part b)
; Rewrite procedure-application syntax so applications start with `call`:
; `(call <operator> <operand1> <operand2> ...)`.
; Implement `application?`, `operator`, and `operands`.

(define (application? exp) false)
(define (operator exp) '())
(define (operands exp) '())
