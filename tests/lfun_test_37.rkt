(define (bump [x : Integer]) : Integer (+ x 1))
(let ([y 0])
  (begin
    (or #t (begin (set! y (bump y)) #t))
    y))
