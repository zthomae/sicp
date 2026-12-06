(define (div-series num denom)
  (let ((c (stream-car denom)))
    (if (= c 0)
        (error "Division by zero constant term")
        (scale-stream
         (mul-series num (invert-unit-series (scale-stream denom (/ 1 c))))
         (/ 1 c)))))

(define tangent-series (div-series sine-series cosine-series))
