(define (sum7 [a : Integer] [b : Integer] [c : Integer] [d : Integer] [e : Integer] [f : Integer] [g : Integer]) : Integer
  (+ a (+ b (+ c (+ d (+ e (+ f g)))))))
(define (apply7 [fn : (Integer Integer Integer Integer Integer Integer Integer -> Integer)]
                [x1 : Integer] [x2 : Integer] [x3 : Integer] [x4 : Integer]
                [x5 : Integer] [x6 : Integer] [x7 : Integer]) : Integer
  (fn x1 x2 x3 x4 x5 x6 x7))
(apply7 sum7 2 3 4 5 6 7 8)
