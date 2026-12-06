; Exercise 3.48
; Implement deadlock-avoidance via numbered accounts:
; - `(make-account-and-serializer balance id)`: supports `'withdraw`, `'deposit`,
;   `'balance`, `'serializer`, and `'id`
; - `(serialized-exchange account1 account2)`: always enters the serializer of
;   the lower-numbered account first
; Prerequisites provided: `make-serializer`, `exchange`.

(define (make-account-and-serializer balance id)
  (lambda (m) (error "not implemented")))

(define (serialized-exchange account1 account2)
  (error "not implemented"))
