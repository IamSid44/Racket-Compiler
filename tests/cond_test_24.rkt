(let ([sum 0])
  (let ([i 1])
    (begin
      (while (<= i 10)
        (begin
          (set! sum (+ sum i))
          (set! i (+ i 1))))
      sum)))
