(define (write_first [v : (Vector Integer Integer)] [x : Integer]) : Integer
  (begin
    (vector-set! v 0 x)
    0))

(let ([v (vector 10 20)])
  (begin
    (write_first v 99)
    (vector-ref v 0)))
