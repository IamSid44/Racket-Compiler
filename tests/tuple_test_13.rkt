(let ([v (vector (vector 1 2) (vector 3 4))])
  (let ([inner (vector-ref v 0)])
    (vector-ref inner 1)))
