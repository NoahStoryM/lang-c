#lang racket/base
(require racket/match "kernel.rkt")
(provide lower)

;; Both candidates have the same input types. Only the result is deferred.
(define additions '((Int32 . s32le-add-wrap) (Int64 . s32le-add-wide)))
;; An unresolved call is also the result type shared by its local bindings.
(struct addition (form left right [result-type #:mutable]))

(define (location-type type)
  (match type
    [`(Mutable-Box ,t) #:when (memq t '(Int32 Int64)) t]
    [_ #f]))

(define (lower input)
  (define sources (make-hasheq))
  (define (read-form stx)
    (define items (syntax->list stx))
    (define form (if items (map read-form items) (syntax->datum stx)))
    (when (pair? form) (hash-set! sources form stx))
    form)
  (define forms (if (syntax? input) (read-form input) input))
  (define (bad message form)
    (raise-syntax-error 'c message (or (hash-ref sources form #f) form)))
  (define (parameter-name param)
    (match (and (symbol? param) (regexp-match #rx"^&(.+)$" (symbol->string param)))
      [(list _ name) (string->symbol name)]
      [_ (bad "expected an & parameter" param)]))
  (define (infer-value expr env)
    (match expr
      [`(< ,left ,right)
       (when (hash-has-key? env '<) (bad "expected < to name the comparison operator" expr))
       (values `(s64le<? ,(check-value left 'Int64 env) ,(check-value right 'Int64 env))
               'Boolean)]
      [`(+ ,left ,right)
       (when (hash-has-key? env '+) (bad "expected + to name the addition operator" expr))
       (define call
         (addition expr (check-value left 'Int32 env) (check-value right 'Int32 env) #f))
       (values call call)]
      [`(ann ,value ,type)
       (unless (memq type '(Int32 Int64 Boolean))
         (bad "expected Int32, Int64, or Boolean in ann" expr))
       (values (check-value value type env) type)]
      [x #:when (symbol? x)
       (match (hash-ref env x #f)
         [`(Mutable-Box ,type) (values `(memory-ref ,x ,(if (eq? type 'Int32) 4 8)) type)]
         [type #:when (or (memq type '(Int32 Int64 Boolean)) (addition? type))
          (values x type)]
         [_ (bad "expected a bound value name" x)])]
      [_ (bad "expected a value name, binary comparison, binary addition, or ann" expr)]))
  (define (check-value expr expected env)
    (define-values (lowered actual) (infer-value expr env))
    (cond
      [(addition? actual)
       (unless (assq expected additions)
         (bad (format "expected ~a, but + returns Int32 or Int64" expected) expr))
       (define previous (addition-result-type actual))
       (when (and previous (not (eq? previous expected)))
         (bad (format "conflicting result types for + (~a and ~a)" previous expected)
              (addition-form actual)))
       (set-addition-result-type! actual expected)]
      [(not (eq? actual expected))
       (bad (format "expected ~a, got ~a" expected actual) expr)])
    lowered)
  (define (resolve tree)
    (match tree
      [(addition form left right result-type)
       (unless result-type
         (define signatures (for/list ([candidate (in-list additions)])
                              `(→ Int32 Int32 ,(car candidate))))
         (bad (format "ambiguous +. Candidate signatures are ~s" signatures) form))
       `(,(cdr (assq result-type additions)) ,(resolve left) ,(resolve right))]
      [xs #:when (pair? xs) (map resolve xs)]
      [_ tree]))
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
       (define type (location-type (hash-ref env x #f)))
       (unless type (bad "assignment needs a caller location" x))
       (cons `(memory-set! ,x ,(check-value rhs type env)) (body rest env))]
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
                  (andmap location-type types))
       (bad "expected (Mutable-Box Int32) or (Mutable-Box Int64) for each parameter" types))
     (define params (map parameter-name args))
     (define env (for/hash ([p (in-list params)] [type (in-list types)]) (values p type)))
     (check-kernel (resolve `(define (,proc ,@params) ,(sequence (body stmts env)))))]
    [_ (bad "expected a signature and a procedure definition" forms)]))
