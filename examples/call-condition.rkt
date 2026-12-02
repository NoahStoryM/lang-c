#lang c
(: write-and-test! (→ (Mutable-Box Int64) Int64 (Mutable-Box Int64) Boolean))
(define (write-and-test! &dst value &probe)
  (set! dst value)
  (< probe dst))

(: truth (→ Boolean Boolean))
(define (truth flag) flag)

(: choose! (→ (Mutable-Box Int64) (Mutable-Box Int64) (Mutable-Box Int64) Void))
(define (choose! &dst &other &probe)
  (define saved dst)
  (if (truth (write-and-test! &dst other &probe))
      (set! other probe)
      (set! other saved)))
