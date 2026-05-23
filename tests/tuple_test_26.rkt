(let ([v1 (vector 30 40)])
  (let ([v2 (vector 50 60)])
    (let ([choice #t])
      (if choice
          (+ (vector-ref v1 0) (vector-ref v2 1))
          (+ (vector-ref v1 1) (vector-ref v2 0))))))
