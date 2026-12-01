#lang c
(: add-narrow! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int32) Void))
(define (add-narrow! &x &y &out)
  (set! out (+ x y)))
