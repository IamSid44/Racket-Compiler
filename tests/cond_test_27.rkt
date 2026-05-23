(let ([x 0])
  (let ([y 0])
    (begin
      (while (< x 10)
        (begin
          (if (< x 5)
            (set! y (+ y 1))
            (set! y (+ y 2)))
          (set! x (+ x 1))))
      y)))
