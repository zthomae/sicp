; Exercise 1.1
; Fill in #:todo with the result of evaluating each expression.
; Use #:no-output for forms that only establish definitions.
; Do not change the expressions themselves.

(check-output 10 10)
(check-output (+ 5 3 4) 12)
(check-output (- 9 1) 8)
(check-output (/ 6 2) 3)
(check-output (+ (* 2 4) (- 4 6)) 6)
(check-output (define a 3) #:no-output)
(check-output (define b (+ a 1)) #:no-output)
(check-output (+ a b (* a b)) 19)
(check-output (= a b) #f)
(check-output (if (and (> b a) (< b (* a b)))
                  b
                  a)
              4)
(check-output (cond ((= a 4) 6)
                    ((= b 4) (+ 6 7 a))
                    (else 25))
              16)
(check-output (+ 2 (if (> b a) b a)) 6)
(check-output (* (cond ((> a b) a)
                       ((< a b) b)
                       (else -1))
                 (+ a 1))
              16)
