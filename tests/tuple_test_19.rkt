(let ([v1 (vector 77)])
  (let ([v2 v1])
    (if (eq? v1 v2) 333 444)))
