(let ([v (vector 100 200 300)])
  (begin (vector-set! v 1 999) (vector-ref v 1)))
