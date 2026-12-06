(define (unless->if exp)
  (make-if (cadr exp) (cadddr exp) (caddr exp)))
