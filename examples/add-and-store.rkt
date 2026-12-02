#lang c
(: add-wide (→ Int32 Int32 Int64))
(define (add-wide x y)
  (+ x y))

(: add-and-store! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int64) Void))
(define (add-and-store! &x &y &out)
  (define sum (add-wide x y))
  (set! out sum))
