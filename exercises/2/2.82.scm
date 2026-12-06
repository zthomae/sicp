; Exercise 2.82
; Generalize `apply-generic` to handle coercion in the general case of multiple
; arguments: try coercing all arguments to the type of the first argument, then
; to the type of the second argument, and so on.
; Prerequisites provided: generic arithmetic (`put`, `get`, `put-coercion`,
; `get-coercion`, `type-tag`, `contents`, etc.).

(define (apply-generic op . args)
  (error "not implemented"))
