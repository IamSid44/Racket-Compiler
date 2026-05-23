(let ([flag #t])
  (let ([x 0])
    (begin
      (while flag
        (begin
          (set! x (+ x 1))
          (if (>= x 3)
            (set! flag #f)
            (void))))
      x)))
