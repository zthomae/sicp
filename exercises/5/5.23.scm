; Exercise 5.23
; Extend the explicit-control evaluator to handle derived expressions `cond`
; and `let` by defining:
; - `derived-dispatch-insts`: controller instructions spliced into `eval-dispatch`
; - `derived-handler-insts`: controller labels/instructions (`ev-cond`, `ev-let`)
;   that transform `(reg exp)` using `cond->if` / `let->combination` and jump
;   back to `eval-dispatch`
; Prerequisites provided: SICP §5.4 EC-evaluator (`make-eceval`, `run-eceval`,
; `setup-environment`, operations `cond?`, `cond->if`, `let?`, `let->combination`).

(define derived-dispatch-insts '())
(define derived-handler-insts '())
