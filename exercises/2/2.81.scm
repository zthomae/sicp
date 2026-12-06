; Exercise 2.81
; Modify `apply-generic` so that it does not try coercion if the two arguments
; already have the same type (preventing infinite recursion when a self-coercion
; is installed in the coercion table).
; Prerequisites provided: generic arithmetic (`put`, `get`, `put-coercion`,
; `get-coercion`, `type-tag`, `contents`, `apply-generic`, etc.).

(define (apply-generic op . args)
  (let ((type-tags (map type-tag args)))
    (let ((proc (get op type-tags)))
      (if proc
          (apply proc (map contents args))
          (if (= (length args) 2)
              (let ((type1 (car type-tags))
                    (type2 (cadr type-tags))
                    (a1 (car args))
                    (a2 (cadr args)))
                (let ((t1->t2 (get-coercion type1 type2))
                      (t2->t1 (get-coercion type2 type1)))
                  (cond (t1->t2 (apply-generic op (t1->t2 a1) a2))
                        (t2->t1 (apply-generic op a1 (t2->t1 a2)))
                        (else (error "No method for these types" (list op type-tags))))))
              (error "No method for these types" (list op type-tags)))))))
