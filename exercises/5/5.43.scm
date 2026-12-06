; Exercise 5.43
; Modify `compile-lambda-body` so that internal definitions in a `lambda` body
; are scanned out into a `let` binding them to `'*unassigned*` followed by `set!`
; assignments (as in Exercise 4.16) before compiling the body.
; Prerequisites provided: SICP §5.5 compiler (including `definition?`,
; `definition-variable`, `definition-value`, `let?`, `let->combination`,
; `lambda-parameters`, `lambda-body`, `compile-sequence`, etc.).

(define (compile-lambda-body exp proc-entry)
  (let ((formals (lambda-parameters exp)))
    (append-instruction-sequences
     (make-instruction-sequence '(env proc argl) '(env)
      `(,proc-entry
        (assign env (op compiled-procedure-env) (reg proc))
        (assign env (op extend-environment) (const ,formals) (reg argl) (reg env))))
     (compile-sequence (lambda-body exp) 'val 'return))))
