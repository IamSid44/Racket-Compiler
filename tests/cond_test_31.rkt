(let ([x 0])
  (let ([y (begin
              (while (< x 3)
                (set! x (+ x 1)))
              x)])
    (+ y 10)))
