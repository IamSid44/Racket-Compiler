(let ([a (read)])
  (let ([b (if (not (< a 10)) (+ a 1) (- a 1))])
    (if (let ([c (> b 5)]) c) (+ b 100) (- b 100))))