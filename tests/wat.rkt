#lang racket/base
(require rackunit "../c/emit-wat.rkt")

(test-case "valid kernel forms outside the WAT subset fail before printing a module"
  (for ([program
         (in-list
          '((define (f p) (memory-set! p (memory-ref p 0)))
            (define (f p) (memory-set! p (memory-ref p 5)))
            (define (f p) (memory-set! p (s32le-add-wrap (memory-ref p 4) (memory-ref p 4))))
            (#%procedures (define (id (n 4)) 4 (#%return n)))
            (#%procedures (define (unused (b boolean)) boolean (#%return b))
                          (define (entry (a address)) void (memory-set! a (memory-ref a 1))))))])
    (define out (open-output-string))
    (check-exn #rx"unsupported in the WAT experiment" (λ () (emit-wat program out)))
    (check-equal? (get-output-string out) "")))
