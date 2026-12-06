; Exercise 5.2
(define factorial-machine
  (make-machine
   '(n product counter t)
   (list (list '> >) (list '* *) (list '+ +))
   '((assign product (const 1))
     (assign counter (const 1))
    test-counter
     (test (op >) (reg counter) (reg n))
     (branch (label factorial-done))
     (assign t (op *) (reg product) (reg counter))
     (assign product (reg t))
     (assign counter (op +) (const 1) (reg counter))
     (goto (label test-counter))
    factorial-done)))
