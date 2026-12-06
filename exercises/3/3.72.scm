(define (sq-sum p) (+ (square (car p)) (square (cadr p))))
(define sq-pairs (weighted-pairs integers integers sq-sum))

(define (find-3-ways s)
  (let ((w1 (sq-sum (stream-car s)))
        (w2 (sq-sum (stream-car (stream-cdr s))))
        (w3 (sq-sum (stream-car (stream-cdr (stream-cdr s))))))
    (if (and (= w1 w2) (= w2 w3))
        (cons-stream w1 (find-3-ways (stream-cdr (stream-cdr (stream-cdr s)))))
        (find-3-ways (stream-cdr s)))))

(define sum-of-two-squares-3-ways (find-3-ways sq-pairs))
