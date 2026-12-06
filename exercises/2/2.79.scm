(put 'equ? '(scheme-number scheme-number) =)
(put 'equ? '(rational rational)
     (lambda (x y) (= (* (numer x) (denom y)) (* (numer y) (denom x)))))
(put 'equ? '(complex complex)
     (lambda (x y) (and (= (real-part x) (real-part y))
                        (= (imag-part x) (imag-part y)))))

(define (equ? x y) (apply-generic 'equ? x y))
