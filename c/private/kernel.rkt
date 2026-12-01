#lang racket/base
(require racket/list racket/match)
(provide check-kernel)

;; A module contains one procedure. Its S-expression is also the interchange
;; format for the interpreter, the printer and the C emitter.
(define (check-kernel program)
  (define (bad message form) (raise-syntax-error 'c/kernel message form))
  (define (check-address name env)
    (unless (eq? (hash-ref env name #f) 'address)
      (bad "expected a bound address" name)))
  ;; Value kinds are snapshot widths or 'boolean. Addresses are separate.
  (define (value-kind expr env)
    (match expr
      [`(memory-ref ,p ,n) #:when (byte? n)
       (check-address p env)
       n]
      [`(s64le<? ,left ,right)
       (for ([operand (in-list (list left right))])
         (unless (equal? (value-kind operand env) 8)
           (bad "s64le<? expects an eight-byte snapshot" operand)))
       'boolean]
      [(? symbol? x)
       (define kind (hash-ref env x #f))
       (unless (or (byte? kind) (eq? kind 'boolean))
         (bad "expected a bound value" x))
       kind]
      [_ (bad "expected a value name, memory-ref, or s64le<?" expr)]))
  (define (statement stmt env)
    (match stmt
      [`(memory-set! ,p ,v)
       (check-address p env)
       (unless (byte? (value-kind v env))
         (bad "memory-set! expects a snapshot" v))]
      [`(#%begin ,stmts ..1)
       (for ([s (in-list stmts)]) (statement s env))]
      [`(#%let ([,x ,rhs]) ,body) #:when (symbol? x)
       (statement body (hash-set env x (value-kind rhs env)))]
      [`(#%if ,test ,consequent ,alternate)
       (unless (eq? (value-kind test env) 'boolean)
         (bad "#%if expects a Boolean condition" test))
       (statement consequent env)
       (statement alternate env)]
      [_ (bad "expected memory-set!, #%begin, #%if, or a single-binding #%let" stmt)]))
  (match program
    [`(define (,proc ,params ...) ,body)
     #:when (and (symbol? proc) (andmap symbol? params))
     (when (check-duplicates params) (bad "duplicate address parameter" params))
     (define env (for/hash ([p (in-list params)]) (values p 'address)))
     (statement body env)]
    [_ (bad "expected one procedure definition with a single body" program)])
  program)
