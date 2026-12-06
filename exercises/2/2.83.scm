(put 'raise '(integer) (lambda (n) (make-rational n 1)))
(put 'raise '(rational) (lambda (r) (make-real (* 1.0 (/ (numer r) (denom r))))))
(put 'raise '(real) (lambda (x) (make-complex-from-real-imag x 0.0)))

(define (raise x) (apply-generic 'raise x))
