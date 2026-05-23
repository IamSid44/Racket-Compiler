(define (inc [x : Integer]) : Integer (+ x 1))
(define (dec [x : Integer]) : Integer (- x 1))
(define (step [f : (Integer -> Integer)] [x : Integer]) : Integer (f x))
(define (choose [flag : Boolean]) : (Integer -> Integer)
  (if flag inc dec))
(define (sum7 [a : Integer] [b : Integer] [c : Integer] [d : Integer]
              [e : Integer] [f : Integer] [g : Integer]) : Integer
  (+ a (+ b (+ c (+ d (+ e (+ f g)))))))
(define (driver [n : Integer]) : Integer
  (let ([i 0])
    (let ([acc 0])
      (let ([flag #t])
        (let ([v (vector 1 2 3 4 5 6 7)])
          (begin
            (while (< i n)
              (begin
                (if (and flag (not (eq? i 2)))
                    (begin
                      (set! acc (+ acc (step (choose flag) i)))
                      (vector-set! v 0 (+ (vector-ref v 0) 1)))
                    (set! acc (+ acc i)))
                (set! flag (not flag))
                (set! i (+ i 1))))
            (+ acc
               (sum7 (vector-ref v 0)
                     (vector-ref v 1)
                     (vector-ref v 2)
                     (vector-ref v 3)
                     (vector-ref v 4)
                     (vector-ref v 5)
                     (vector-ref v 6)))))))))
(driver 4)
