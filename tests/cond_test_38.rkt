(let ([i 0])
  (let ([j 0])
    (begin
      (while (< i 2)
        (begin
          (set! j 0)
          (while (< j 2)
            (begin
              (set! i (+ i 1))
              (set! j (+ j 1))))))
      i)))
