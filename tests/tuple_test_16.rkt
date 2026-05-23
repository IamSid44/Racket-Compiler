(let ([v (vector 7 8 9)])
  (begin (vector-set! v 1 (+ (vector-ref v 0) (vector-ref v 2)))
         (vector-ref v 1)))
