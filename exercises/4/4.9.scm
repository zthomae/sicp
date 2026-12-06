(define (while->combination exp)
  (let ((pred (cadr exp))
        (body (cddr exp)))
    (list 'let
          '((while-loop '*unassigned*))
          (list 'set!
                'while-loop
                (make-lambda '()
                             (list (make-if pred
                                            (sequence->exp (append body (list '(while-loop))))
                                            ''done))))
          '(while-loop))))
