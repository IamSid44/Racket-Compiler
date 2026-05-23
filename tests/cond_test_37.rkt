(let ([i 0])
  (begin
    (while (begin (set! i (+ i 1)) (< i 3))
      (set! i (+ i 1)))
    i))
