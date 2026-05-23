(let ([x 5])
  (+ (let ([y 3]) (+ x y))
     (let ([y 7]) (+ x y))))
