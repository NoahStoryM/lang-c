#lang c
(define-syntax store-once!
  (syntax-rules ()
    [(_ dst rhs)
     (begin
       (define tmp rhs)
       (set! dst tmp))]))

(: twice! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int64) Void))
(define (twice! &x &tmp &wide)
  (store-once! x (+ x tmp))
  (store-once! wide (+ tmp x)))
