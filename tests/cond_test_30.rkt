(let ([x 1])
  (begin
    (set! x (+ x 1))
    (set! x (+ x 1))
    (set! x (+ x 1))
    (set! x (+ x 1))
    x))
