(define (inc [x : Integer]) : Integer
  (+ x 1))
(define (dec [x : Integer]) : Integer
  (- x 1))
(define (use [f : (Integer -> Integer)] [x : Integer]) : Integer
  (begin
    (set! f dec)
    (f x)))
(use inc 10)
