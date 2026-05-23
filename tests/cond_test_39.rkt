(let ([x 5])
  (begin
    (while (not (eq? x 0))
      (set! x (- x 1)))
    x))
