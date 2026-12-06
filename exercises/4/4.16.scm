(define (scan-out-defines body)
  (define (split exps defs others)
    (cond ((null? exps) (cons (reverse defs) (reverse others)))
          ((definition? (car exps))
           (split (cdr exps) (cons (car exps) defs) others))
          (else
           (split (cdr exps) defs (cons (car exps) others)))))
  (let* ((parts (split body '() '()))
         (defs (car parts))
         (others (cdr parts)))
    (if (null? defs)
        body
        (list (cons 'let
                    (cons (map (lambda (d) (list (definition-variable d) ''*unassigned*)) defs)
                          (append (map (lambda (d) (list 'set! (definition-variable d) (definition-value d))) defs)
                                  others)))))))
