(define (flip [b : Boolean]) : Boolean (not b))
(let ([v (vector #t)])
  (begin
    (while (vector-ref v 0)
      (vector-set! v 0 (flip (vector-ref v 0))))
    (if (vector-ref v 0) 1 2)))
