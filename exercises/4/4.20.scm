(define (letrec->let exp)
  (let ((bindings (cadr exp))
        (body (cddr exp)))
    (cons 'let
          (cons (map (lambda (b) (list (car b) ''*unassigned*)) bindings)
                (append (map (lambda (b) (list 'set! (car b) (cadr b))) bindings)
                        body)))))
