#lang c
(: first (→ Int32 Int32 Int32))
(define (first saved ignored) saved)

(: overwrite! (→ (Mutable-Box Int32) Int32 Int32))
(define (overwrite! &dst replacement)
  (set! dst replacement)
  dst)

(: keep-first! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int32) Void))
(define (keep-first! &x &y &out)
  (set! out (first x (overwrite! &x y))))
