#lang racket/base
(require racket/list racket/match)
(provide check-kernel)

;; A module contains one procedure. Its S-expression is also the interchange
;; format for the interpreter, the printer and the C emitter.
(define (check-kernel program)
  (define (bad message form) (raise-syntax-error 'c/kernel message form))
  (define (lookup env name kind)
    (unless (eq? (hash-ref env name #f) kind)
      (bad (format "expected a bound ~a" kind) name)))
  (define (value expr env)
    (match expr
      [`(memory-ref ,p ,n) #:when (byte? n)
       (lookup env p 'address)]
      [x #:when (symbol? x)
       (lookup env x 'snapshot)]
      [_ (bad "expected a snapshot or (memory-ref address byte-count)" expr)]))
  (define (statement stmt env)
    (match stmt
      [`(memory-set! ,p ,v)
       (lookup env p 'address)
       (value v env)]
      [`(#%begin ,stmts ..1)
       (for ([s (in-list stmts)]) (statement s env))]
      [`(#%let ([,x ,rhs]) ,body) #:when (symbol? x)
       (value rhs env)
       (statement body (hash-set env x 'snapshot))]
      [_ (bad "expected memory-set!, #%begin, or a single-binding #%let" stmt)]))
  (match program
    [`(define (,proc ,params ...) ,body)
     #:when (and (symbol? proc) (andmap symbol? params))
     (when (check-duplicates params) (bad "duplicate address parameter" params))
     (define env (for/hash ([p (in-list params)]) (values p 'address)))
     (statement body env)]
    [_ (bad "expected one procedure definition with a single body" program)])
  program)
