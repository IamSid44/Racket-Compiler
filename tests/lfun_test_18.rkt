(define (sum7 [a : Integer] [b : Integer] [c : Integer] [d : Integer] [e : Integer] [f : Integer] [g : Integer]) : Integer
  (+ a (+ b (+ c (+ d (+ e (+ f g)))))))
(define (id7 [f : (Integer Integer Integer Integer Integer Integer Integer -> Integer)]) : (Integer Integer Integer Integer Integer Integer Integer -> Integer)
  f)
((id7 sum7) 5 4 3 2 1 0 9)
