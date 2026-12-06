(define (has-cycle? x)
  (let ((visited '()))
    (define (loop cur)
      (cond ((not (pair? cur)) false)
            ((memq cur visited) true)
            (else
             (set! visited (cons cur visited))
             (loop (cdr cur)))))
    (loop x)))
