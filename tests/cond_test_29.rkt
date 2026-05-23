(let ([x (read)])
  (let ([count 0])
    (begin
      (while (> x 0)
        (begin
          (set! count (+ count 1))
          (set! x (- x 1))))
      count)))
