; Exercise 5.11 (part b)
(define (make-save inst machine stack pc)
  (let* ((register-name (stack-inst-reg-name inst))
         (reg (get-register machine register-name)))
    (lambda ()
      (push stack (cons register-name (get-contents reg)))
      (advance-pc pc))))

(define (make-restore inst machine stack pc)
  (let* ((to-register (stack-inst-reg-name inst))
         (reg (get-register machine to-register)))
    (lambda ()
      (let* ((stack-entry (pop stack))
             (from-register (car stack-entry))
             (stack-value (cdr stack-entry)))
        (if (eq? from-register to-register)
            (begin
              (set-contents! reg stack-value)
              (advance-pc pc))
            (error (string-append "Tried to restore from register "
                                  (symbol->string from-register)
                                  " into register "
                                  (symbol->string to-register)
                                  " -- ASSEMBLE")))))))
