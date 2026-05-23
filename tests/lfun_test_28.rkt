(define (lt3 [x : Integer]) : Boolean
  (< x 3))
(let ([i 0])
  (begin
    (while (lt3 i)
      (set! i (+ i 1)))
    i))
