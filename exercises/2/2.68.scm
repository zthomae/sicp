(define (encode-symbol symbol tree)
  (cond ((not (memq symbol (symbols tree))) (error "bad symbol"))
        ((leaf? tree) '())
        ((memq symbol (symbols (left-branch tree)))
         (cons 0 (encode-symbol symbol (left-branch tree))))
        (else
         (cons 1 (encode-symbol symbol (right-branch tree))))))
