#lang racket/base
(require rackunit "../c/private/surface.rkt" "../c/interpreter.rkt"
         (prefix-in surface: "../examples/swap.rkt")
         (prefix-in handwritten: "../examples/swap-kernel.rkt")
         (prefix-in max2: "../examples/max2.rkt")
         (prefix-in max2-hand: "../examples/max2-kernel.rkt"))

(test-case "the surface module exports the handwritten kernel"
  (check-equal? surface:kernel handwritten:kernel)
  (define memory (bytes-copy #"abcdefghABCDEFGH"))
  (interpret! surface:kernel memory 0 8)
  (check-equal? memory #"ABCDEFGHabcdefgh")
  (interpret! surface:kernel memory 0 0)
  (check-equal? memory #"ABCDEFGHabcdefgh"))

(test-case "lowering wraps only multi-statement sequences in #%begin"
  (check-equal?
   (lower '((: copy (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (copy &a &b)
              (define tmp a)
              (set! b tmp))))
   '(define (copy a b)
      (#%let ([tmp (memory-ref a 8)])
        (memory-set! b tmp))))
  (check-equal?
   (lower '((: overwrite (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (overwrite &a &b)
              (set! a b)
              (define tmp a)
              (set! b tmp))))
   '(define (overwrite a b)
      (#%begin
        (memory-set! a (memory-ref b 8))
        (#%let ([tmp (memory-ref a 8)])
          (memory-set! b tmp))))))

(test-case "surface begin splices definitions and statements into the surrounding body"
  (check-equal?
   (lower '((: swap (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (swap &a &b)
              (begin
                (begin (define tmp a))
                (set! a b))
              (begin)
              (set! b tmp))))
   handwritten:kernel))

(test-case "max2! lowers to the handwritten branch and signed comparison"
  (check-equal? max2:kernel max2-hand:kernel)
  (check-equal?
   (lower '((: copy (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (copy &a &b)
              (define smaller? (< a b))
              (if smaller? (set! a b) (set! b a)))))
   '(define (copy a b)
      (#%let ([smaller? (s64le<? (memory-ref a 8) (memory-ref b 8))])
        (#%if smaller? (memory-set! a (memory-ref b 8)) (memory-set! b (memory-ref a 8)))))))

(test-case "surface contexts enforce Boolean and Int64"
  (define signature '(: copy (→ (Mutable-Box Int64) (Mutable-Box Int64) Void)))
  (for ([stmt (in-list '((if a (set! a b) (set! b a))
                         (set! a (< a b))
                         (if (< a (< a b)) (set! a b) (set! b a))))]
        [message (in-list '(#rx"expected Boolean, got Int64"
                            #rx"expected Int64, got Boolean"
                            #rx"expected Int64, got Boolean"))])
    (check-exn message (λ () (lower (list signature `(define (copy &a &b) ,stmt)))))))

(test-case "annotation, address binding and assignment errors occur during lowering"
  (define signature '(: copy (→ (Mutable-Box Int64) Void)))
  (for ([definition (in-list '((define (wrong &a) (set! a a))
                               (define (copy a) (set! a a))
                               (define (copy &a &b) (set! a b))
                               (define (copy &a) (define x a) (set! x a))
                               (define (copy &a) (set! a missing))
                               (define (copy &a) (begin))
                               (define (copy &a) (define x a) (begin))
                               (define (copy &a) (begin (define x a) (define x a)) (set! a x))))])
    (check-exn exn:fail:syntax? (λ () (lower (list signature definition))))))
