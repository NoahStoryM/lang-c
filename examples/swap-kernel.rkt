#lang c/kernel
(define (swap a b)
  (#%let ([tmp (memory-ref a 8)])
    (#%begin
      (memory-set! a (memory-ref b 8))
      (memory-set! b tmp))))
