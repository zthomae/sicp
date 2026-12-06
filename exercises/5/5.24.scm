; Exercise 5.24
; Implement `cond` as a new BASIC special form in the explicit-control evaluator
; (without calling `cond->if`):
; - `cond-dispatch-insts`: instructions spliced into `eval-dispatch`
; - `cond-handler-insts`: controller labels/instructions evaluating clauses
;   directly using `cond-clauses`, `cond-else-clause?`, `cond-predicate`,
;   `cond-actions`, `null?`, `car`, `cdr`, and `ev-sequence`
; Prerequisites provided: SICP §5.4 EC-evaluator (`make-eceval`, `run-eceval`, etc.).

(define cond-dispatch-insts '())
(define cond-handler-insts '())
