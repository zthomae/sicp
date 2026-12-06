; Exercise 5.36
; Modify `construct-arglist` (and any helper) in the SICP compiler so that
; procedure operands are evaluated left-to-right instead of right-to-left.
; Prerequisites provided: SICP §5.5 compiler (`compile`, `make-instruction-sequence`,
; `append-instruction-sequences`, `preserving`, `statements`, etc.).

(define (construct-arglist operand-codes)
  (let ((operand-codes (reverse operand-codes)))
    (if (null? operand-codes)
        (make-instruction-sequence '() '(argl)
         '((assign argl (const ()))))
        (let ((code-to-get-last-arg
               (append-instruction-sequences
                (car operand-codes)
                (make-instruction-sequence '(val) '(argl)
                 '((assign argl (op list) (reg val)))))))
          (if (null? (cdr operand-codes))
              code-to-get-last-arg
              (preserving '(env)
               code-to-get-last-arg
               (code-to-get-rest-args (cdr operand-codes))))))))
