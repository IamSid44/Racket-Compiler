(define (sum7 [a : Integer] [b : Integer] [c : Integer] [d : Integer] [e : Integer] [f : Integer] [g : Integer]) : Integer
  (+ a (+ b (+ c (+ d (+ e (+ f g)))))))
(define (choose_sum7 [flag : Boolean]) : (Integer Integer Integer Integer Integer Integer Integer -> Integer)
  (if flag sum7 sum7))
((choose_sum7 #t) 1 2 3 4 5 6 7)