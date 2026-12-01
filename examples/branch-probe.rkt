#lang c/kernel
(define (branch-probe a b extra)
  (#%if (s64le<? (memory-ref a 8) (memory-ref b 8))
    (memory-set! a (memory-ref b 8))
    (#%begin
      (memory-set! b (memory-ref a 8))
      (memory-set! a (memory-ref extra 1)))))
