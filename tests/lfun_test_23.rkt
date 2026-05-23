(define (is_positive [x : Integer]) : Boolean
  (> x 0))

(if (is_positive 7)
    11
    22)