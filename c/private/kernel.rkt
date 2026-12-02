#lang racket/base
(require racket/list racket/match)
(provide check-kernel addition-width procedures (struct-out proc))

(define (addition-width op)
  (case op
    [(s32le-add-wrap) 4]
    [(s32le-add-wide) 8]
    [else #f]))

(struct proc (name params kinds result body) #:transparent)

(define (procedures program)
  (define (bad form) (raise-syntax-error 'c/kernel "invalid procedure definition" form))
  (match program
    [`(define (,(? symbol? name) ,(? symbol? params) ...) ,body)
     (list (proc name params (make-list (length params) 'address) 'void body))]
    [`(#%procedures ,defs ..1)
     (for/list ([d defs])
       (match d
         [`(define (,(? symbol? name) (,(? symbol? params) ,kinds) ...) ,result ,body)
          #:when (and (andmap (λ (k) (member k '(address 4 8 boolean))) kinds)
                      (member result '(void 4 8 boolean)))
          (proc name params kinds result body)]
         [_ (bad d)]))]
    [_ (bad program)]))

(define (check-kernel program)
  (define (bad message form) (raise-syntax-error 'c/kernel message form))
  (define defs (procedures program))
  (define table (for/hash ([p defs]) (values (proc-name p) p)))
  (unless (= (length defs) (hash-count table)) (bad "duplicate procedure" program))
  (define edges (make-hasheq))
  (define current-name (make-parameter #f))
  (define (check-call name args env)
    (define p (hash-ref table name (λ () (bad "unknown callee" name))))
    (hash-update! edges (current-name) (λ (xs) (cons name xs)) '())
    (unless (= (length args) (length (proc-kinds p))) (bad "wrong call arity" name))
    (for ([arg args] [k (proc-kinds p)])
      (cond [(eq? k 'address) (check-address arg env)]
            [(not (equal? k (value-kind arg env))) (bad "wrong argument kind" arg)]))
    (proc-result p))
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
      [`(#%call ,name ,args ...)
       (define k (check-call name args env))
       (when (eq? k 'void) (bad "void call used as value" expr))
       k]
      [x #:when (symbol? x)
       (define kind (hash-ref env x #f))
       (unless (or (byte? kind) (eq? kind 'boolean))
         (bad "expected a bound value" x))
       kind]
      [_ (bad "expected a value name, memory-ref, comparison, or addition" expr)]))
  (define (statement stmt env expected)
    (match stmt
      [`(#%return ,v)
       (unless (equal? (value-kind v env) expected) (bad "unexpected return kind" stmt))]
      [`(#%call ,name ,args ...)
       (unless (and (eq? expected 'void) (eq? (check-call name args env) 'void))
         (bad "expected void call" stmt))]
      [`(memory-set! ,p ,v)
       (unless (eq? expected 'void) (bad "missing return value" stmt))
       (check-address p env)
       (unless (byte? (value-kind v env))
         (bad "memory-set! expects a snapshot" v))]
      [`(#%begin ,stmts ..1)
       (for ([s (in-list (drop-right stmts 1))]) (statement s env 'void))
       (statement (last stmts) env expected)]
      [`(#%let ([,x ,rhs]) ,body) #:when (symbol? x)
       (statement body (hash-set env x (value-kind rhs env)) expected)]
      [`(#%if ,test ,consequent ,alternate)
       (unless (eq? (value-kind test env) 'boolean)
         (bad "#%if expects a Boolean condition" test))
       (statement consequent env expected)
       (statement alternate env expected)]
      [_ (bad "expected memory-set!, #%begin, #%if, or a single-binding #%let" stmt)]))
  (for ([p defs])
    (when (check-duplicates (proc-params p)) (bad "duplicate parameter" (proc-name p)))
    (parameterize ([current-name (proc-name p)])
      (statement (proc-body p) (make-immutable-hash (map cons (proc-params p) (proc-kinds p)))
                 (proc-result p))))
  ;; Only acyclic direct calls in this slice.
  (define visited (make-hasheq))
  (define (visit name)
    (case (hash-ref visited name #f)
      [(active) (bad "recursive call cycle" name)]
      [(done) (void)]
      [else (hash-set! visited name 'active)
            (for-each visit (hash-ref edges name '()))
            (hash-set! visited name 'done)]))
  (for-each visit (map proc-name defs))
  program)
