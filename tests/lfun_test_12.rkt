(define (sumv [v : (Vector Integer Integer)]) : Integer
  (+ (vector-ref v 0) (vector-ref v 1)))
(sumv (vector (read) (read)))
