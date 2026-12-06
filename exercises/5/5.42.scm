; Exercise 5.42
; Rewrite `compile-variable` and `compile-assignment` (taking 4 arguments:
; `exp`, `target`, `linkage`, `ct-env`) to emit `lexical-address-lookup` and
; `lexical-address-set!` when `find-variable` finds the variable in `ct-env`,
; falling back to `lookup-variable-value` / `set-variable-value!` when `'not-found`.
; Prerequisites provided: 4-arg SICP compiler with `ct-env` and `find-variable`.

(define (compile-variable exp target linkage ct-env)
  (end-with-linkage linkage
   (make-instruction-sequence '(env) (list target)
    `((assign ,target (op lookup-variable-value) (const ,exp) (reg env))))))

(define (compile-assignment exp target linkage ct-env)
  (let ((var (assignment-variable exp))
        (get-value-code (compile (assignment-value exp) 'val 'next ct-env)))
    (end-with-linkage linkage
     (preserving '(env)
      get-value-code
      (make-instruction-sequence '(env val) (list target)
       `((perform (op set-variable-value!) (const ,var) (reg val) (reg env))
         (assign ,target (const ok))))))))
