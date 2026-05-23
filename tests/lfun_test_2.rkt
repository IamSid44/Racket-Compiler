(define (inc [x : Integer]) : Integer (+ x 1))
(define (apply1 [f : (Integer -> Integer)] [x : Integer]) : Integer
  (f x))
(apply1 inc 10)
