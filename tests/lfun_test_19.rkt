(define (inc [x : Integer]) : Integer
  (+ x 1))

(define (get_inc) : (Integer -> Integer)
  inc)

((get_inc) 41)
