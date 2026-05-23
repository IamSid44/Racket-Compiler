(define (foo [x : Integer]) : Integer (+ x 1))
(define (use_shadow [foo : Integer]) : Integer
  foo)
(use_shadow 17)
