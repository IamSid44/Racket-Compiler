(let ([x 10])
  (let ([y 0])
    (begin
      (if (> x 5)
        (begin (set! y (+ x 1)) (set! x (- x 1)))
        (begin (set! y (- x 1)) (set! x (+ x 1))))
      (+ x y))))
