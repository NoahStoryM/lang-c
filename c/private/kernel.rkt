#lang racket/base
(require racket/list racket/match)
(provide check-kernel addition-width)

(define (addition-width op)
  (case op
    [(s32le-add-wrap) 4]
    [(s32le-add-wide) 8]
    [else #f]))

;; A module contains one procedure. Its S-expression is also the interchange
;; format for the interpreter, the printer and the C emitter.
(define (check-kernel program)
  (define (bad message form) (raise-syntax-error 'c/kernel message form))
  (define (check-address name env)
    (unless (eq? (hash-ref env name #f) 'address)
      (bad "expected a bound address" name)))
  (define (check-operands left right width message env)
    (for ([operand (in-list (list left right))])
      (unless (equal? (value-kind operand env) width)
        (bad message operand))))
  ;; Value kinds are snapshot widths or 'boolean. Addresses are separate.
  (define (value-kind expr env)
    (match expr
      [`(memory-ref ,p ,n) #:when (byte? n)
       (check-address p env)
       n]
      [`(s64le<? ,left ,right)
       (check-operands left right 8 "s64le<? expects an eight-byte snapshot" env)
       'boolean]
      [`(,op ,left ,right) #:when (addition-width op)
       (check-operands left right 4 (format "~a expects a four-byte snapshot" op) env)
       (addition-width op)]
      [x #:when (symbol? x)
       (define kind (hash-ref env x #f))
       (unless (or (byte? kind) (eq? kind 'boolean))
         (bad "expected a bound value" x))
       kind]
      [_ (bad "expected a value name, memory-ref, comparison, or addition" expr)]))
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
