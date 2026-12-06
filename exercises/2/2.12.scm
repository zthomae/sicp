(define (make-center-percent c p)
  (make-center-width c (* (abs c) (/ p 100.0))))

(define (percent i)
  (* 100.0 (/ (width i) (abs (center i)))))
