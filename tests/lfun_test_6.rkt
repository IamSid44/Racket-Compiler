(define (inc [x : Integer]) : Integer (+ x 1))
(define (twice [f : (Integer -> Integer)] [x : Integer]) : Integer
  (f (f x)))
(twice inc 10)
