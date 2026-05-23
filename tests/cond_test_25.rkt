(let ([x 1])
  (begin
    (set! x (+ x 1))
    (begin
      (set! x (+ x 1))
      (+ x 10))))
