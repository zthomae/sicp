(define (make-frame variables values)
  (cons '*frame* (map cons variables values)))

(define (frame-variables frame)
  (map car (cdr frame)))

(define (frame-values frame)
  (map cdr (cdr frame)))

(define (add-binding-to-frame! var val frame)
  (set-cdr! frame (cons (cons var val) (cdr frame)))
  frame)
