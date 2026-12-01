#lang racket/base
(require rackunit "../c/interpreter.rkt" "../c/private/kernel.rkt"
         (prefix-in swap: "../examples/swap-kernel.rkt")
         (prefix-in snapshot: "../examples/snapshot-kernel.rkt"))

(test-case "distinct and identical caller addresses"
  (define initial (bytes-append (integer->integer-bytes 3 8 #t #f)
                                (integer->integer-bytes 7 8 #t #f)))
  (define memory (bytes-copy initial))
  (interpret! swap:kernel memory 0 0)
  (check-equal? memory initial)
  (interpret! swap:kernel memory 0 8)
  (check-equal? memory (bytes-append (subbytes initial 8) (subbytes initial 0 8))))

(test-case "overwriting the source preserves a saved three-byte read"
  (define memory (bytes-copy #"oldNEW...!"))
  (interpret! snapshot:kernel memory 0 3 6)
  (check-equal? memory #"NEWNEWold!"))

(test-case "bounds are checked at each access"
  (define memory (make-bytes 2 42))
  (check-exn #rx"out-of-bounds" (lambda () (interpret! swap:kernel memory 0 1)))
  (check-equal? memory (bytes 42 42)))

(test-case "addresses and snapshots have distinct uses"
  (for ([bad (in-list '((define (f p p) (memory-set! p (memory-ref p 1)))
                        (define (f p) (memory-set! p p))
                        (define (f p) (memory-set! missing (memory-ref p 1)))
                        (define (f p) (memory-set! p (memory-ref p -1)))))])
    (check-exn exn:fail? (lambda () (check-kernel bad)))))
