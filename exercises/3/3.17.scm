(define (count-pairs x)
  (let ((visited '()))
    (define (walk node)
      (cond ((or (not (pair? node)) (memq node visited)) 0)
            (else
             (set! visited (cons node visited))
             (+ 1 (walk (car node)) (walk (cdr node))))))
    (walk x)))
