; Exercise 2.49
; Use `segments->painter` to define three primitive painters:
; - `outline-painter`: draws the outline of the designated frame
; - `x-painter`: draws an "X" by connecting opposite corners of the frame
; - `diamond-painter`: draws a diamond by connecting the midpoints of the sides
; Prerequisites provided: `segments->painter`, `make-segment`, `make-vect`.

(define outline-painter (segments->painter '()))
(define x-painter (segments->painter '()))
(define diamond-painter (segments->painter '()))
