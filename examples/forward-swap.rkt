#lang c
(: swap (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
(define (swap &a &b)
  (define tmp a)
  (set! a b)
  (set! b tmp))

(: forward! (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
(define (forward! &x &y) (swap &x &y))
