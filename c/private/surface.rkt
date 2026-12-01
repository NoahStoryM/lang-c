#lang racket/base
(require racket/match "kernel.rkt")
(provide lower)

(define (lower forms)
  (define (bad message form) (raise-syntax-error 'c message form))
  (define (parameter-name param)
    (match (and (symbol? param) (regexp-match #rx"^&(.+)$" (symbol->string param)))
      [(list _ name) (string->symbol name)]
      [_ (bad "expected an & parameter" param)]))
  (define (value x env)
    (case (hash-ref env x #f)
      [(location) `(memory-ref ,x 8)]
      [(local) x]
      [else (bad "expected a bound value name" x)]))
  (define (sequence stmts)
    (match stmts
      ['() (bad "expected a nonempty procedure body" forms)]
      [`(,stmt) stmt]
      [_ `(#%begin ,@stmts)]))
  (define (body stmts env)
    (match stmts
      ['() '()]
      [`((begin ,inner ...) . ,rest)
       (body (append inner rest) env)]
      [`((define ,x ,rhs) . ,rest) #:when (symbol? x)
       (when (hash-has-key? env x) (bad "duplicate binding" x))
       (define lowered-rest (body rest (hash-set env x 'local)))
       (when (null? lowered-rest)
         (bad "expected a statement after the local definition" x))
       (list `(#%let ([,x ,(value rhs env)])
                ,(sequence lowered-rest)))]
      [`((set! ,x ,rhs) . ,rest)
       (unless (eq? (hash-ref env x #f) 'location)
         (bad "assignment needs a caller location" x))
       (cons `(memory-set! ,x ,(value rhs env)) (body rest env))]
      [_ (bad "expected a local definition, assignment, or begin" (car stmts))]))
  (match forms
    [`((: ,name (→ ,types ... Void))
       (define (,proc ,args ...) ,stmts ..1))
     #:when (symbol? proc)
     (unless (eq? name proc) (bad "signature must name the defined procedure" name))
     (unless (and (= (length types) (length args))
                  (andmap (λ (t) (equal? t '(Mutable-Box Int64))) types))
       (bad "expected (Mutable-Box Int64) for each parameter" types))
     (define params (map parameter-name args))
     (define env (for/hash ([p (in-list params)]) (values p 'location)))
     (check-kernel `(define (,proc ,@params) ,(sequence (body stmts env))))]
    [_ (bad "expected a signature and a procedure definition" forms)]))
