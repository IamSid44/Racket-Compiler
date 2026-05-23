(define (sum_down [n : Integer] [acc : Integer]) : Integer
  (begin
    (if (eq? n 0)
        acc
        (sum_down (- n 1) (+ acc n)))))
(sum_down 20 0)
