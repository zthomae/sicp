(define (make-f)
  (let ((called false))
    (lambda (x)
      (if called
          0
          (begin (set! called true) x)))))
