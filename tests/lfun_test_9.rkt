(define (mk_and_sum [x : Integer] [y : Integer]) : Integer
  (let ([v (vector x y)])
    (+ (vector-ref v 0) (vector-ref v 1))))
(mk_and_sum 30 5)
