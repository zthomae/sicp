(define (pick-7-a x) (car (cdr (car (cdr (cdr x))))))
(define (pick-7-b x) (car (car x)))
(define (pick-7-c x) (cadadr (cadadr (cadadr x))))
