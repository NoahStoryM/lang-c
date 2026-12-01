#lang racket/base
(require racket/match "kernel.rkt")
(provide lower)

(define (lower forms)
  (define (bad message form) (raise-syntax-error 'c message form))
  (define (parameter-name param)
    (match (and (symbol? param) (regexp-match #rx"^&(.+)$" (symbol->string param)))
      [(list _ name) (string->symbol name)]
      [_ (bad "expected an & parameter" param)]))
  (define (infer-value expr env)
    (match expr
      [`(< ,left ,right)
       (when (hash-has-key? env '<) (bad "expected < to name the comparison operator" expr))
       ;; The only supported signature is (→ Int64 Int64 Boolean).
       (values `(s64le<? ,(check-value left 'Int64 env) ,(check-value right 'Int64 env))
               'Boolean)]
      [(? symbol? x)
       (match (hash-ref env x #f)
         ['(Mutable-Box Int64) (values `(memory-ref ,x 8) 'Int64)]
         [(and type (or 'Int64 'Boolean)) (values x type)]
         [_ (bad "expected a bound value name" x)])]
      [_ (bad "expected a value name or a binary comparison" expr)]))
  (define (check-value expr expected env)
    (define-values (lowered actual) (infer-value expr env))
    (unless (eq? actual expected)
      (bad (format "expected ~a, got ~a" expected actual) expr))
    lowered)
  (define (sequence stmts [context forms])
    (match stmts
      ['() (bad "expected a nonempty statement body" context)]
      [`(,stmt) stmt]
      [_ `(#%begin ,@stmts)]))
  (define (body stmts env)
    (match stmts
      ['() '()]
      [`((begin ,inner ...) . ,rest)
       (body (append inner rest) env)]
      [`((define ,x ,rhs) . ,rest) #:when (symbol? x)
       (when (hash-has-key? env x) (bad "duplicate binding" x))
       (define-values (value type) (infer-value rhs env))
       (define lowered-rest (body rest (hash-set env x type)))
       (when (null? lowered-rest)
         (bad "expected a statement after the local definition" x))
       (list `(#%let ([,x ,value]) ,(sequence lowered-rest)))]
      [`((set! ,x ,rhs) . ,rest)
       (unless (equal? (hash-ref env x #f) '(Mutable-Box Int64))
         (bad "assignment needs a caller location" x))
       (cons `(memory-set! ,x ,(check-value rhs 'Int64 env)) (body rest env))]
      [`((if ,test ,consequent ,alternate) . ,rest)
       (define condition (check-value test 'Boolean env))
       (cons `(#%if ,condition
                    ,(sequence (body (list consequent) env) consequent)
                    ,(sequence (body (list alternate) env) alternate))
             (body rest env))]
      [_ (bad "expected a local definition, assignment, begin, or if" (car stmts))]))
  (match forms
    [`((: ,name (→ ,types ... Void))
       (define (,proc ,args ...) ,stmts ..1))
     #:when (symbol? proc)
     (unless (eq? name proc) (bad "signature must name the defined procedure" name))
     (unless (and (= (length types) (length args))
                  (andmap (λ (t) (equal? t '(Mutable-Box Int64))) types))
       (bad "expected (Mutable-Box Int64) for each parameter" types))
     (define params (map parameter-name args))
     (define env (for/hash ([p (in-list params)] [type (in-list types)]) (values p type)))
     (check-kernel `(define (,proc ,@params) ,(sequence (body stmts env))))]
    [_ (bad "expected a signature and a procedure definition" forms)]))
