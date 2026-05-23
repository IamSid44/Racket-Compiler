(let ([v (vector 1 2 3)])
  (begin (vector-set! v 0 10)
         (begin (vector-set! v 2 30)
                (+ (vector-ref v 0) (vector-ref v 2)))))
