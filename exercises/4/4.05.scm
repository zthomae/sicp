(define (expand-clauses clauses)
  (if (null? clauses)
      'false
      (let ((first (car clauses))
            (rest (cdr clauses)))
        (cond ((cond-else-clause? first)
               (if (null? rest)
                   (sequence->exp (cond-actions first))
                   (error "ELSE clause isn't last")))
              ((and (pair? (cond-actions first))
                    (eq? (car (cond-actions first)) '=>))
               (list (make-lambda '(v)
                                  (list (make-if 'v
                                                 (list (cadr (cond-actions first)) 'v)
                                                 (expand-clauses rest))))
                     (cond-predicate first)))
              (else
               (make-if (cond-predicate first)
                        (sequence->exp (cond-actions first))
                        (expand-clauses rest)))))))

(define (cond->if exp)
  (expand-clauses (cond-clauses exp)))
