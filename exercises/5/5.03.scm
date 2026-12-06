; Exercise 5.3
(define sqrt-machine
  (make-machine
   '(x guess guess-temp next-term)
   (list (list '* *) (list '- -) (list '/ /) (list '+ +) (list '< <) (list 'abs abs))
   '((assign guess (const 1.0))
    test-guess
     (assign guess-temp (op *) (reg guess) (reg guess))
     (assign guess-temp (op -) (reg guess-temp) (reg x))
     (assign guess-temp (op abs) (reg guess-temp))
     (test (op <) (reg guess-temp) (const 0.001))
     (branch (label sqrt-done))
    improve-guess
     (assign next-term (op /) (reg x) (reg guess))
     (assign guess (op +) (reg guess) (reg next-term))
     (assign guess (op /) (reg guess) (const 2))
     (goto (label test-guess))
    sqrt-done)))
