(define (bump [x : Integer]) : Integer
  (begin
    (set! x (+ x 1))
    x))
(bump 41)
