(define (xor a b) (and (or a b) (not (and a b))))

(define (distinct? items)
  (cond ((null? items) true)
        ((null? (cdr items)) true)
        ((member (car items) (cdr items)) false)
        (else (distinct? (cdr items)))))

(define (liars-puzzle)
  (define result '())
  (let loop-b ((b 1))
    (if (<= b 5)
        (begin
          (let loop-e ((e 1))
            (if (<= e 5)
                (begin
                  (let loop-j ((j 1))
                    (if (<= j 5)
                        (begin
                          (let loop-k ((k 1))
                            (if (<= k 5)
                                (begin
                                  (let loop-m ((m 1))
                                    (if (<= m 5)
                                        (begin
                                          (if (and (distinct? (list b e j k m))
                                                   (xor (= k 2) (= b 3))
                                                   (xor (= e 1) (= j 2))
                                                   (xor (= j 3) (= e 5))
                                                   (xor (= k 2) (= m 4))
                                                   (xor (= m 4) (= b 1)))
                                              (set! result
                                                    (list (list 'betty b)
                                                          (list 'ethel e)
                                                          (list 'joan j)
                                                          (list 'kitty k)
                                                          (list 'mary m))))
                                          (loop-m (+ m 1)))))
                                  (loop-k (+ k 1)))))
                          (loop-j (+ j 1)))))
                  (loop-e (+ e 1)))))
          (loop-b (+ b 1)))))
  result)
