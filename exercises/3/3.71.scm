(define (cube-sum p) (+ (cube (car p)) (cube (cadr p))))
(define cube-pairs (weighted-pairs integers integers cube-sum))

(define (find-ramanujan s)
  (let ((w1 (cube-sum (stream-car s)))
        (w2 (cube-sum (stream-car (stream-cdr s)))))
    (if (= w1 w2)
        (cons-stream w1 (find-ramanujan (stream-cdr (stream-cdr s))))
        (find-ramanujan (stream-cdr s)))))

(define ramanujan-numbers (find-ramanujan cube-pairs))
