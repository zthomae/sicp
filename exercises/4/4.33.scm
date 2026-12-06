; Exercise 4.33
; Modify `eval-quotation` in the lazy evaluator so that quoted lists like
; `'(a b c)` evaluate to lazy lists constructed with the evaluator's `cons`
; (while non-pair quoted values like `'a` or `'()` evaluate directly).
; Prerequisites provided: SICP §4.2 lazy evaluator (`mc-eval`, `actual-value`,
; `setup-environment`, `text-of-quotation`, etc.).

(define (eval-quotation exp env)
  (text-of-quotation exp))
