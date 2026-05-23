(define (step [x : Integer]) : Integer
  (+ x 2))

(define (run [f : (Integer -> Integer)] [n : Integer]) : Integer
  (let ([i 0])
    (let ([acc 1])
      (let ([flag #t])
        (begin
          (while (< i n)
            (begin
              (if (and flag (not (eq? i 2)))
                  (set! acc (f acc))
                  (set! acc (+ acc i)))
              (set! flag (not flag))
              (set! i (+ i 1))))
          acc)))))

(run step 5)
