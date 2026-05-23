(let ([i 0])
  (let ([sum 0])
    (let ([keep (vector 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)])
      (begin
        (while (< i 5000)
          (begin
            (let ([tmp (vector i (+ i 1) (+ i 2) (+ i 3)
                               (+ i 4) (+ i 5) (+ i 6) (+ i 7)
                               (+ i 8) (+ i 9) (+ i 10) (+ i 11)
                               (+ i 12) (+ i 13) (+ i 14) (+ i 15))])
              (begin
                (set! sum (+ sum (vector-ref tmp 0)))
                (set! keep tmp)))
            (set! i (+ i 1))))
        (+ sum (vector-ref keep 15))))))
