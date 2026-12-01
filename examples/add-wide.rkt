#lang c
(: add-wide! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int64) Void))
(define (add-wide! &x &y &out)
  (define tmp (+ x y))
  (set! out tmp))
