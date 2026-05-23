(let ([x 1])
  (let ([y (let ([x 10])
              (begin (set! x (+ x 5)) x))])
    (+ x y)))
