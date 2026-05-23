(let ([v (vector 2 4 6 8 10)])
  (begin (vector-set! v 0 (- (vector-ref v 4)))
         (vector-ref v 0)))
