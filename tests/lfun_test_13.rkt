(define (inc [x : Integer]) : Integer
  (+ x 1))
((vector-ref (vector inc) 0) 10)