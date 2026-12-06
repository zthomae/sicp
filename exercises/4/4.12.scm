(define (scan-frame var frame on-found on-missing)
  (define (scan vars vals)
    (cond ((null? vars) (on-missing))
          ((eq? var (car vars)) (on-found vals))
          (else (scan (cdr vars) (cdr vals)))))
  (scan (frame-variables frame) (frame-values frame)))

(define (traverse-env var env on-found on-empty)
  (if (eq? env the-empty-environment)
      (on-empty)
      (scan-frame var
                  (first-frame env)
                  on-found
                  (lambda () (traverse-env var (enclosing-environment env) on-found on-empty)))))

(define (lookup-variable-value var env)
  (traverse-env var env car (lambda () (error "Unbound variable"))))

(define (set-variable-value! var val env)
  (traverse-env var env (lambda (vals) (set-car! vals val)) (lambda () (error "Unbound variable"))))

(define (define-variable! var val env)
  (let ((frame (first-frame env)))
    (scan-frame var
                frame
                (lambda (vals) (set-car! vals val))
                (lambda () (add-binding-to-frame! var val frame)))))
