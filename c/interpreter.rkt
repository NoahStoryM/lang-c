#lang racket/base
(require racket/match "private/kernel.rkt")
(provide interpret!)

;; The host supplies the region once, at entry. Only addresses appear among
;; the procedure's arguments. Bindings in env are offsets, snapshots, or Booleans.
(define (interpret! program memory . addresses)
  (check-kernel program)
  (unless (and (bytes? memory) (not (immutable? memory)))
    (raise-argument-error 'interpret! "mutable bytes" memory))
  (match-define `(define (,name ,params ...) ,body) program)
  (unless (= (length params) (length addresses))
    (raise-arguments-error 'interpret!
                           "wrong number of byte offsets"
                           "procedure" name
                           "expected" (length params)
                           "given" (length addresses)))
  (for ([addr (in-list addresses)])
    (unless (exact-nonnegative-integer? addr)
      (raise-argument-error 'interpret! "exact-nonnegative-integer?" addr)))
  (define (offset p n env)
    (define i (hash-ref env p))
    (unless (<= (+ i n) (bytes-length memory))
      (raise-arguments-error 'interpret!
                             "out-of-bounds memory access"
                             "offset" i
                             "width" n
                             "region size" (bytes-length memory)))
    i)
  (define (value expr env)
    (match expr
      [`(memory-ref ,p ,n)
       (define i (offset p n env))
       (bytes->immutable-bytes (subbytes memory i (+ i n)))]
      [`(s64le<? ,left ,right)
       (< (integer-bytes->integer (value left env) #t #f)
          (integer-bytes->integer (value right env) #t #f))]
      [`(,op ,left ,right) #:when (addition-width op)
       (define sum (+ (integer-bytes->integer (value left env) #t #f)
                      (integer-bytes->integer (value right env) #t #f)))
       (bytes->immutable-bytes
        (case (addition-width op)
          [(4) (integer->integer-bytes (modulo sum (expt 2 32)) 4 #f #f)]
          [(8) (integer->integer-bytes sum 8 #t #f)]))]
      [x (hash-ref env x)]))
  (define (statement stmt env)
    (match stmt
      [`(memory-set! ,p ,rhs)
       (define v (value rhs env))
       (bytes-copy! memory (offset p (bytes-length v) env) v)]
      [`(#%begin ,stmts ...)
       (for ([s (in-list stmts)]) (statement s env))]
      [`(#%let ([,x ,rhs]) ,nested)
       (statement nested (hash-set env x (value rhs env)))]
      [`(#%if ,test ,consequent ,alternate)
       (statement (if (value test env) consequent alternate) env)]))
  (define env (make-immutable-hash (map cons params addresses)))
  (statement body env))
