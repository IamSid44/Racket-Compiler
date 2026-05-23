(define (test_and [x : Integer]) : Integer
  (let ([y 0])
    (begin
      (and #f (begin (set! y (+ y 1)) #t))
      y)))
(test_and 5)
