(define (left-branch m) (car m))
(define (right-branch m) (cadr m))
(define (branch-length b) (car b))
(define (branch-structure b) (cadr b))

(define (branch-weight b)
  (let ((s (branch-structure b)))
    (if (pair? s) (total-weight s) s)))

(define (total-weight m)
  (+ (branch-weight (left-branch m))
     (branch-weight (right-branch m))))

(define (branch-torque b)
  (* (branch-length b) (branch-weight b)))

(define (branch-balanced? b)
  (let ((s (branch-structure b)))
    (if (pair? s) (balanced? s) true)))

(define (balanced? m)
  (and (= (branch-torque (left-branch m))
          (branch-torque (right-branch m)))
       (branch-balanced? (left-branch m))
       (branch-balanced? (right-branch m))))
