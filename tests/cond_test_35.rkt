(let ([x 20])
  (let ([count 0])
    (begin
      (while (> x 0)
        (begin
          (set! x (- x 2))
          (set! count (+ count 1))))
      count)))
