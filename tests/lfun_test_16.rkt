(define (sum7 [a : Integer] [b : Integer] [c : Integer] [d : Integer] [e : Integer] [f : Integer] [g : Integer]) : Integer
  (+ a (+ b (+ c (+ d (+ e (+ f g)))))))
(define (consume7 [h : (Integer Integer Integer Integer Integer Integer Integer -> Integer)]) : Integer
  (h 1 1 1 1 1 1 1))
(define (make_consumer [flag : Boolean]) : ((Integer Integer Integer Integer Integer Integer Integer -> Integer) -> Integer)
  (if flag consume7 consume7))
((make_consumer #t) sum7)
