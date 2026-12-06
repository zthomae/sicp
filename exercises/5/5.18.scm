; Exercise 5.18
; Modify `make-register` so that registers accept `'trace-on`, `'trace-off`,
; and `'trace-log`. When tracing is on, each `'set` records
; `(list name old-value new-value)` in execution order in `'trace-log`.
; Prerequisites provided: SICP §5.2 register-machine simulator.

(define (make-register name)
  (let ((contents '*unassigned*))
    (define (dispatch message)
      (cond ((eq? message 'get) contents)
            ((eq? message 'set)
             (lambda (value) (set! contents value)))
            (else
             (error "Unknown request -- REGISTER" message))))
    dispatch))
