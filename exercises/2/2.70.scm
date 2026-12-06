(define rock-tree
  (generate-huffman-tree
   '((A 2) (GET 2) (SHA 3) (WAH 1) (BOOM 1) (JOB 2) (NA 16) (YIP 9))))

(define rock-encoded
  (encode
   '(GET A JOB
     SHA NA NA NA NA NA NA NA NA
     GET A JOB
     SHA NA NA NA NA NA NA NA NA
     WAH YIP YIP YIP YIP YIP YIP YIP YIP YIP
     SHA BOOM)
   rock-tree))
