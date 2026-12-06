; Exercise 5.21
(define count-leaves-rec-machine
  (make-machine
   '(tree val continue temp)
   (list (list 'null? null?) (list 'pair? pair?) (list 'car car) (list 'cdr cdr) (list '+ +))
   '(start-machine
      (assign continue (label count-leaves-done))
     recurse-test
      (test (op null?) (reg tree))
      (branch (label base-case))
      (test (op pair?) (reg tree))
      (branch (label recurse))
      (assign val (const 1))
      (goto (reg continue))
     recurse
      (save continue)
      (assign continue (label after-recurse-1))
      (save tree)
      (assign tree (op car) (reg tree))
      (goto (label recurse-test))
     after-recurse-1
      (assign continue (label after-recurse-2))
      (restore tree)
      (assign tree (op cdr) (reg tree))
      (save val)
      (goto (label recurse-test))
     after-recurse-2
      (restore temp)
      (assign val (op +) (reg val) (reg temp))
      (restore continue)
      (goto (reg continue))
     base-case
      (assign val (const 0))
      (goto (reg continue))
     count-leaves-done)))

(define count-leaves-iter-machine
  (make-machine
   '(tree val n continue)
   (list (list 'null? null?) (list 'pair? pair?) (list 'car car) (list 'cdr cdr) (list '+ +))
   '(start-machine
      (assign continue (label count-leaves-done))
      (assign val (const 0))
      (assign n (const 0))
     count-iter
      (test (op null?) (reg tree))
      (branch (label base-case))
      (test (op pair?) (reg tree))
      (branch (label recurse))
      (assign val (op +) (reg n) (const 1))
      (goto (reg continue))
     recurse
      (save continue)
      (assign continue (label after-recurse))
      (save tree)
      (assign tree (op car) (reg tree))
      (goto (label count-iter))
     after-recurse
      (restore tree)
      (assign tree (op cdr) (reg tree))
      (assign n (reg val))
      (restore continue)
      (goto (label count-iter))
     base-case
      (assign val (reg n))
      (goto (reg continue))
     count-leaves-done)))
