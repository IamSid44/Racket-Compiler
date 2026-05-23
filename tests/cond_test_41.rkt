(let ([flag #t])
  (let ([x 0])
    (begin
      (while flag
        (begin
          (set! x (+ x 1))
          (set! flag (not flag))))
      x)))
