(define (make_pair [x : Integer] [y : Integer]) : (Vector Integer Integer)
  (vector x y))
(let ([v (make_pair 5 6)])
  (begin
    (vector-set! v 1 (+ (vector-ref v 0) (vector-ref v 1)))
    (vector-ref v 1)))
