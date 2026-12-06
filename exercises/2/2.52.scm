; Exercise 2.52
; a. Define `wave-with-smile` by adding a smile to `wave-segments`.
; b. Modify `corner-split` to apply `flip-horiz` to the base case and bottom-left painter.
; c. Modify `square-limit` so the patterns face outward.

(define wave-with-smile
  (segments->painter
   (append wave-segments
           (list
            (make-segment (make-vect 0.44 0.78) (make-vect 0.5 0.74))
            (make-segment (make-vect 0.5 0.74) (make-vect 0.56 0.78))))))

(define (corner-split painter n)
  (if (= n 0)
      (flip-horiz painter)
      (let ((up (up-split painter (- n 1)))
            (right (right-split painter (- n 1))))
        (let ((top-left (beside up up))
              (bottom-right (below up right))
              (corner (corner-split painter (- n 1))))
          (beside (below (flip-horiz painter) top-left)
                  (below bottom-right corner))))))

(define (square-limit painter n)
  (let ((combine4 (square-of-four identity flip-horiz
                                  flip-vert rotate180)))
    (combine4 (corner-split painter n))))
