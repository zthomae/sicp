; Exercise 2.45
; Define `split` as a general splitting operation so that:
; `(define right-split (split beside below))`
; `(define up-split (split below beside))`
; Prerequisites provided: picture language (`beside`, `below`, etc.).

(define (split combine1 combine2)
  (lambda (painter n) painter))
