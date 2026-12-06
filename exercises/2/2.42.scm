(define empty-board '())

(define (adjoin-position new-row k rest-of-queens)
  (cons (cons new-row k) rest-of-queens))

(define (safe? k positions)
  (let ((new-queen (car positions))
        (others (cdr positions)))
    (define (iter rest)
      (cond ((null? rest) true)
            (else
             (let ((q (car rest)))
               (if (or (= (car new-queen) (car q))
                       (= (abs (- (car new-queen) (car q)))
                          (abs (- (cdr new-queen) (cdr q)))))
                   false
                   (iter (cdr rest)))))))
    (iter others)))
