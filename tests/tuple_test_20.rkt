(let ([v (vector 11 22 33 44 55)])
  (+ (+ (vector-ref v 0) (vector-ref v 1))
     (+ (vector-ref v 3) (vector-ref v 4))))
