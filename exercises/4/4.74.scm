; Exercise 4.74
; Implement `simple-stream-flatmap` and `simple-flatten` for streams whose
; elements are either `the-empty-stream` or a singleton stream.
; Prerequisites provided: SICP §4.4 query evaluator stream primitives
; (`stream-map`, `stream-filter`, `stream-null?`, `stream-car`, `stream-cdr`,
; `singleton-stream`, `stream->list`, `the-empty-stream`).

(define (simple-stream-flatmap proc s)
  (simple-flatten (stream-map proc s)))

(define (simple-flatten stream)
  the-empty-stream)
