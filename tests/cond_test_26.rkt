(let ([x 10])
  (begin
    (while (and (> x 0) (not (eq? x 5)))
      (set! x (- x 1)))
    x))
