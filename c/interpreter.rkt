#lang racket/base
(require racket/match "private/kernel.rkt")
(provide interpret!)

;; The host supplies the region once, at entry. Only addresses appear among
;; the procedure's arguments. Bindings in env are offsets or immutable bytes.
(define (interpret! program memory . addresses)
  (check-kernel program)
  (unless (and (bytes? memory) (not (immutable? memory)))
    (raise-argument-error 'interpret! "mutable bytes" memory))
  (match-define (list 'define (cons name params) body ...) program)
  (unless (and (= (length params) (length addresses))
               (andmap exact-nonnegative-integer? addresses))
    (error 'interpret! "expected ~a byte offsets for ~a" (length params) name))
  (define (offset p n env)
    (define i (hash-ref env p))
    (unless (<= (+ i n) (bytes-length memory))
      (error 'interpret! "out-of-bounds memory access at ~a for ~a bytes" i n))
    i)
  (define (value expr env)
    (match expr
      [(list 'memory-ref p n)
       (define i (offset p n env))
       (bytes->immutable-bytes (subbytes memory i (+ i n)))]
      [x (hash-ref env x)]))
  (define (statement stmt env)
    (match stmt
      [(list 'memory-set! p rhs)
       (define v (value rhs env))
       (bytes-copy! memory (offset p (bytes-length v) env) v)]
      [(list '#%let (list (list x rhs)) nested ...)
       (define extended (hash-set env x (value rhs env)))
       (for ([s (in-list nested)]) (statement s extended))]))
  (define env (make-immutable-hash (map cons params addresses)))
  (for ([s (in-list body)]) (statement s env)))
