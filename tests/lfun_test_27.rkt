(define (inc [x : Integer]) : Integer
  (+ x 1))
(define (dec [x : Integer]) : Integer
  (- x 1))
(let ([f inc])
  (begin
    (set! f dec)
    (f 10)))
