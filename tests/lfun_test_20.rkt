(define (sum_down_acc [n : Integer] [acc : Integer]) : Integer
  (if (eq? n 0)
      acc
  (sum_down_acc (- n 1) (+ acc n))))

(sum_down_acc 10 0)
