#lang c/kernel
(define (max2! a b out)
  (#%if (s64le<? (memory-ref a 8) (memory-ref b 8))
    (memory-set! out (memory-ref b 8))
    (memory-set! out (memory-ref a 8))))
