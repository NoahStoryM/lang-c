#lang c
(define-syntax store-once!
  (syntax-rules ()
    [(_ dst rhs)
     (begin
       (define tmp rhs)
       (set! dst tmp))]))

(: add! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int64) Void))
(define (add! &x &y &tmp)
  (store-once! tmp (+ x y)))
