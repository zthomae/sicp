(define (deep-reverse x)
  (define (iter rest acc)
    (cond ((null? rest) acc)
          ((pair? (car rest))
           (iter (cdr rest) (cons (deep-reverse (car rest)) acc)))
          (else
           (iter (cdr rest) (cons (car rest) acc)))))
  (iter x '()))
