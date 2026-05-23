(define (inc [x : Integer]) : Integer
  (+ x 1))
(define (add2 [x : Integer]) : Integer
  (+ (inc x) 2))
(add2 10)
