(define (sum_pair [a : Integer] [b : Integer]) : Integer
  (let ([v (vector a b)])
    (+ (vector-ref v 0) (vector-ref v 1))))
(sum_pair (read) (read))
