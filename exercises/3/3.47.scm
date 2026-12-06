; Exercise 3.47
; Implement `(make-semaphore n)` using `make-mutex` (or `test-and-set!`)
; supporting messages:
; - `'acquire`: acquires one permit (decrementing available count)
; - `'release`: releases one permit (incrementing available count, up to `n`)
; - `'available`: returns the number of currently available permits
; Prerequisites provided: `make-mutex`, `test-and-set!`, `clear!`.

(define (make-semaphore n)
  (lambda (m) 0))
