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
  (check-exn exn:fail:contract? (λ () (interpret! swap:kernel memory 0 1)))
  (check-equal? memory (bytes 42 42)))

(test-case "#%begin sequences nested #%let scopes"
  (define program
    '(define (copy-then-overwrite a b c)
       (#%begin
         (#%let ([tmp (memory-ref a 3)])
           (memory-set! b tmp))
         (memory-set! c (memory-ref b 3)))))
  (define memory (bytes-copy #"abc......"))
  (interpret! program memory 0 3 6)
  (check-equal? memory #"abcabcabc"))

(test-case "addresses, snapshots, and single-body forms are checked"
  (for ([bad (in-list '((define (f p p) (memory-set! p (memory-ref p 1)))
                        (define (f p) (memory-set! p p))
                        (define (f p) (memory-set! missing (memory-ref p 1)))
                        (define (f p) (memory-set! p (memory-ref p -1)))
                        (define (f p) (#%begin))
                        (define (f p) (memory-set! p (memory-ref p 1))
                                      (memory-set! p (memory-ref p 1)))
                        (define (f p) (#%let ([x (memory-ref p 1)])
                                        (memory-set! p x)
                                        (memory-set! p x)))
                        (define (f p) (#%begin
                                        (#%let ([x (memory-ref p 1)])
                                          (memory-set! p x))
                                        (memory-set! p x)))))])
    (check-exn exn:fail:syntax? (λ () (check-kernel bad)))))

(test-case "a kernel branch requires a Boolean and comparisons require eight-byte snapshots"
  (define store '(memory-set! p (memory-ref p 1)))
  (for ([test (in-list '((memory-ref p 8) (s64le<? (memory-ref p 4) (memory-ref p 8))))]
        [message (in-list '(#rx"expects a Boolean" #rx"expects an eight-byte snapshot"))])
    (check-exn message (λ () (check-kernel `(define (f p) (#%if ,test ,store ,store))))))
  (check-exn #rx"expects an eight-byte snapshot"
             (λ ()
               (check-kernel `(define (f p)
                                (#%let ([short (memory-ref p 4)])
                                  (#%if (s64le<? short (memory-ref p 8)) ,store ,store))))))
  (check-exn #rx"expects a snapshot"
             (λ ()
               (check-kernel '(define (f p)
                                (memory-set! p (s64le<? (memory-ref p 8) (memory-ref p 8))))))))

(test-case "both kernel additions require four-byte snapshots"
  (for ([op (in-list '(s32le-add-wrap s32le-add-wide))])
    (check-exn #rx"expects a four-byte snapshot"
               (λ ()
                 (check-kernel `(define (f p)
                                  (#%let ([wide (memory-ref p 8)])
                                    (memory-set! p (,op (memory-ref p 4) wide)))))))))

(test-case "handwritten call boundaries are checked before execution"
  (define id '(define (id (n 4)) 4 (#%return n)))
  (for ([stmt (list '(#%call unknown x)
                    '(#%call id)
                    '(#%call id x)
                    '(#%call id (memory-ref x 4))
                    '(memory-set! x (#%call id (memory-ref x 8)))
                    '(#%return (memory-ref x 4)))])
    (check-exn exn:fail:syntax?
               (λ () (check-kernel `(#%procedures ,id (define (run (x address)) void ,stmt)))))))
