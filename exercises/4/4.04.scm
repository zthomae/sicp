(define (eval-and exps env eval-fn)
  (cond ((null? exps) true)
        ((null? (cdr exps)) (eval-fn (car exps) env))
        (else
         (let ((val (eval-fn (car exps) env)))
           (if val (eval-and (cdr exps) env eval-fn) false)))))

(define (eval-or exps env eval-fn)
  (cond ((null? exps) false)
        (else
         (let ((val (eval-fn (car exps) env)))
           (if val val (eval-or (cdr exps) env eval-fn))))))
