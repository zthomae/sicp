; Exercise 5.39
; Implement lexical-address operations over a run-time environment represented
; as a list of frames, where each frame is `(cons variables values)`:
; - `(make-lexical-address frame displacement)`
; - `(lexical-address-frame addr)`
; - `(lexical-address-displacement addr)`
; - `(lexical-address-lookup addr env)`: returns the value at `addr`, signaling
;   an error if the value is `'*unassigned*`
; - `(lexical-address-set! addr val env)`: mutates the slot at `addr` to `val`

(define (make-lexical-address frame displacement) (list frame displacement))
(define (lexical-address-frame addr) (car addr))
(define (lexical-address-displacement addr) (cadr addr))

(define (lexical-address-lookup addr env) (error "not implemented"))
(define (lexical-address-set! addr val env) (error "not implemented"))
