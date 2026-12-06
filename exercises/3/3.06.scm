(define rand
  (let ((x 1))
    (lambda (m)
      (cond ((eq? m 'generate)
             (set! x (rand-update x))
             x)
            ((eq? m 'reset)
             (lambda (new-val) (set! x new-val)))
            (else (error "Unknown request"))))))
