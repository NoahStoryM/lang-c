#lang racket/base
(require rackunit "../c/private/surface.rkt" "../c/interpreter.rkt"
         (prefix-in surface: "../examples/swap.rkt")
         (prefix-in handwritten: "../examples/swap-kernel.rkt"))

(test-case "the surface module exports the handwritten kernel"
  (check-equal? surface:kernel handwritten:kernel)
  (define memory (bytes-copy #"abcdefghABCDEFGH"))
  (interpret! surface:kernel memory 0 8)
  (check-equal? memory #"ABCDEFGHabcdefgh")
  (interpret! surface:kernel memory 0 0)
  (check-equal? memory #"ABCDEFGHabcdefgh"))

(test-case "annotation, address binding and assignment errors occur during lowering"
  (define signature '(: copy (→ (Mutable-Box Int64) Void)))
  (for ([definition (in-list '((define (wrong &a) (set! a a))
                               (define (copy a) (set! a a))
                               (define (copy &a &b) (set! a b))
                               (define (copy &a) (define x a) (set! x a))
                               (define (copy &a) (set! a missing))))])
    (check-exn exn:fail:syntax? (λ () (lower (list signature definition))))))
