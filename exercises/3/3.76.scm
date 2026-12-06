(define (smooth s)
  (if (or (stream-null? s) (stream-null? (stream-cdr s)))
      the-empty-stream
      (cons-stream (/ (+ (stream-car s) (stream-car (stream-cdr s))) 2)
                   (smooth (stream-cdr s)))))

(define (smoothed-zero-crossings sense-data)
  (let ((smoothed (smooth sense-data)))
    (stream-map sign-change-detector
                smoothed
                (cons-stream 0 smoothed))))
