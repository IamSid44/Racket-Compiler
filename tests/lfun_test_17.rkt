(define (sum7 [a : Integer] [b : Integer] [c : Integer] [d : Integer] [e : Integer] [f : Integer] [g : Integer]) : Integer
  (+ a (+ b (+ c (+ d (+ e (+ f g)))))))
((if #t sum7 sum7) 3 3 3 3 3 3 3)
