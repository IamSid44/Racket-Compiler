(let ([x 0])
  (begin
    (or #t (begin (set! x (+ x 1)) #t))
    x))
