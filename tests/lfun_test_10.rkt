(define (bump_first [v : (Vector Integer Integer)]) : Integer
  (begin
    (vector-set! v 0 (+ (vector-ref v 0) 1))
    (vector-ref v 0)))
(let ([p (vector 9 0)])
  (bump_first p))
