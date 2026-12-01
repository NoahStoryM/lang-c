#lang c
(: max2! (→ (Mutable-Box Int64) (Mutable-Box Int64) (Mutable-Box Int64) Void))
(define (max2! &a &b &out)
  (if (< a b)
      (set! out b)
      (set! out a)))
