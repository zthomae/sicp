; Exercise 4.63
; Define `genesis-rules` as a list of quoted rules for `(grandson ?g ?s)`
; ("`?s` is the grandson of `?g`") and `(son-of ?p ?s)` (if `?w` is the wife of
; `?m` and `?s` is the son of `?w`, then `?s` is the son of `?m`, in addition to
; direct `(son ?m ?s)` facts).
; Prerequisites provided: SICP §4.4 query evaluator.

(define genesis-rules '())
