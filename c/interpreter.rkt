#lang racket/base
(require racket/list racket/match "private/kernel.rkt")
(provide interpret!)

;; The host supplies the region once, at entry. Only addresses appear among
;; the procedure's arguments. Bindings in env are offsets, snapshots, or Booleans.
(define (interpret! program memory . addresses)
  (check-kernel program)
  (unless (and (bytes? memory) (not (immutable? memory)))
    (raise-argument-error 'interpret! "mutable bytes" memory))
  (define defs (procedures program))
  (define table (for/hash ([p defs]) (values (proc-name p) p)))
  (define entry (last defs))
  (define returns? (not (eq? (proc-result entry) 'void)))
  (define count (+ (length (proc-params entry)) (if returns? 1 0)))
  (unless (= count (length addresses))
    (raise-arguments-error 'interpret! "wrong number of byte offsets" "expected" count
                           "given" (length addresses)))
  (for ([addr (in-list addresses)])
    (unless (exact-nonnegative-integer? addr)
      (raise-argument-error 'interpret! "exact-nonnegative-integer?" addr)))
  (define (offset i n)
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
       (define i (offset (hash-ref env p) n))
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
      [`(#%call ,name ,args ...) (call name args env)]
      [x (hash-ref env x)]))
  (define (invoke p args)
    (statement (proc-body p) (make-immutable-hash (map cons (proc-params p) args))))
  (define (call name args env)
    (define p (hash-ref table name))
    (invoke p (for/list ([arg args] [kind (proc-kinds p)])
                (if (eq? kind 'address) (hash-ref env arg) (value arg env)))))
  (define (statement stmt env)
    (match stmt
      [`(#%return ,v) (value v env)]
      [`(#%call ,name ,args ...) (call name args env)]
      [`(memory-set! ,p ,rhs)
       (define v (value rhs env))
       (bytes-copy! memory (offset (hash-ref env p) (bytes-length v)) v)]
      [`(#%begin ,stmts ...)
       (for/last ([s (in-list stmts)]) (statement s env))]
      [`(#%let ([,x ,rhs]) ,nested)
       (statement nested (hash-set env x (value rhs env)))]
      [`(#%if ,test ,consequent ,alternate)
       (statement (if (value test env) consequent alternate) env)]))
  (define args
    (for/list ([addr addresses] [k (proc-kinds entry)])
      (case k
        [(address) addr]
        [(boolean) (not (zero? (bytes-ref memory (offset addr 1))))]
        [else (offset addr k) (bytes->immutable-bytes (subbytes memory addr (+ addr k)))])))
  (define result (invoke entry args))
  (when returns?
    (define data (if (boolean? result) (bytes (if result 1 0)) result))
    (bytes-copy! memory (offset (last addresses) (bytes-length data)) data)))
