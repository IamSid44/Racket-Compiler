(define (first_of [v : (Vector Integer Integer)]) : Integer
  (vector-ref v 0))
(first_of (vector 40 2))
