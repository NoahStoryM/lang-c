#lang racket/base
(require racket/list racket/match "kernel.rkt")
(provide lower)

;; Both candidates have the same input types. Only the result is deferred.
(define additions '((Int32 . s32le-add-wrap) (Int64 . s32le-add-wide)))
;; An unresolved call is also the result type shared by its local bindings.
(struct addition (form left right [result-type #:mutable]))

(struct forwarded-address (name) #:transparent)

(define (location-type type)
  (match type
    [`(Mutable-Box ,t) #:when (memq t '(Int32 Int64)) t]
    [_ #f]))

(define (lower input)
  (define sources (make-hasheq))
  (define (read-form stx)
    (define items (syntax->list stx))
    (define form
      (cond [(syntax-property stx 'c:forwarded-address) => forwarded-address]
            [items (map read-form items)]
            [else (syntax->datum stx)]))
    (when (or (pair? form) (forwarded-address? form)) (hash-set! sources form stx))
    form)
  (define forms (if (syntax? input) (read-form input) input))
  (define (bad message form)
    (raise-syntax-error 'c message (or (hash-ref sources form #f) form)))
  (define (parameter-name param)
    (match (and (symbol? param) (regexp-match #rx"^&(.+)$" (symbol->string param)))
      [(list _ name) (string->symbol name)]
      [_ (bad "expected an & parameter" param)]))
  (define signatures (make-hasheq))
  (define (scalar? t) (memq t '(Int32 Int64 Boolean)))
  (define (kind t)
    (cond [(location-type t) 'address]
          [else (case t [(Int32) 4] [(Int64) 8] [(Boolean) 'boolean] [(Void) 'void])]))
  (define (call expr env)
    (define sig (hash-ref signatures (car expr)))
    (define types (car sig))
    (unless (= (length types) (length (cdr expr))) (bad "wrong call arity" expr))
    (define args
      (for/list ([t (in-list types)] [arg (in-list (cdr expr))])
        (cond [(location-type t)
               (define p
                 (cond [(forwarded-address? arg) (forwarded-address-name arg)]
                       ;; Direct callers of lower can also supply unexpanded forms.
                       [(not (hash-has-key? env arg))
                        (parameter-name arg)]
                       [else (bad "expected a forwarded location" expr)]))
               (unless (equal? t (hash-ref env p #f)) (bad "location argument type mismatch" expr))
               p]
              [else (check-value arg t env)])))
    (values `(#%call ,(car expr) ,@args) (cdr sig)))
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
      [(cons f _) #:when (hash-has-key? signatures f)
       (define-values (node result) (call expr env))
       (when (eq? result 'Void) (bad "Void call in value position" expr))
       (values node result)]
      [x #:when (symbol? x)
       (match (hash-ref env x #f)
         [`(Mutable-Box ,type) (values `(memory-ref ,x ,(if (eq? type 'Int32) 4 8)) type)]
         [type #:when (or (memq type '(Int32 Int64 Boolean)) (addition? type))
          (values x type)]
         [_ (bad "expected a bound value name" x)])]
      [_ (bad "expected a value name, binary comparison, binary addition, annotation, or scalar call" expr)]))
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
  ;; Splice begins before deciding which expression supplies a scalar result,
  ;; including when the last syntactic form is an empty begin.
  (define (splice stmt)
    (match stmt
      [`(begin ,inner ...) (append-map splice inner)]
      [_ (list stmt)]))
  (define (body stmts env result)
    (lower-body (append-map splice stmts) env result))
  (define (lower-body stmts env result)
    (match stmts
      ['() '()]
      [`((define ,x ,rhs) . ,rest) #:when (symbol? x)
       (when (hash-has-key? env x) (bad "duplicate binding" x))
       (define-values (value type) (infer-value rhs env))
       (define lowered-rest (lower-body rest (hash-set env x type) result))
       (when (null? lowered-rest)
         (bad "expected a statement after the local definition" x))
       (list `(#%let ([,x ,value]) ,(sequence lowered-rest)))]
      [`((set! ,x ,rhs) . ,rest)
       (define type (location-type (hash-ref env x #f)))
       (unless type (bad "assignment needs a caller location" x))
       (when (and (null? rest) (not (eq? result 'Void))) (bad "expected scalar return" stmts))
       (cons `(memory-set! ,x ,(check-value rhs type env)) (lower-body rest env result))]
      [`((if ,test ,consequent ,alternate) . ,rest)
       (define condition (check-value test 'Boolean env))
       (define branch-result (if (null? rest) result 'Void))
       (cons `(#%if ,condition
                    ,(sequence (body (list consequent) env branch-result) consequent)
                    ,(sequence (body (list alternate) env branch-result) alternate))
             (lower-body rest env result))]
      [(list expr) #:when (not (eq? result 'Void))
       (list `(#%return ,(check-value expr result env)))]
      [(cons (and expr (cons f _)) rest) #:when (hash-has-key? signatures f)
       (define-values (node type) (call expr env))
       (unless (eq? type 'Void) (bad "scalar call in statement position" expr))
       (cons node (lower-body rest env result))]
      [_ (bad "expected a local definition, assignment, conditional, or Void call" (car stmts))]))
  (define definitions
    (let collect ([remaining forms])
      (match remaining
        ['() '()]
        [`((: ,name (→ ,types ... ,result)) (define (,proc ,args ...) ,stmts ..1) . ,rest)
         (unless (and (symbol? name) (eq? name proc)) (bad "signature must name its procedure" name))
         (when (memq name '(define begin set! if ann + <))
           (bad "reserved procedure name" (car remaining)))
         (when (hash-has-key? signatures name) (bad "duplicate procedure" name))
         (unless (and (= (length types) (length args))
                      (andmap (λ (t) (or (location-type t) (scalar? t))) types)
                      (or (scalar? result) (eq? result 'Void)))
           (bad "invalid procedure signature" (car remaining)))
         (define params
           (for/list ([arg args] [t types])
             (cond [(location-type t) (parameter-name arg)]
                   [(and (symbol? arg) (not (regexp-match? #rx"^&" (symbol->string arg)))) arg]
                   [else (bad "expected a by-value parameter" arg)])))
         (hash-set! signatures name (cons types result))
         (cons (list name params types result stmts) (collect rest))]
        [_ (bad "expected signature and definition pairs" remaining)])))
  (define procedures
    (for/list ([d definitions])
      (match-define (list name params types result stmts) d)
      (define env (make-immutable-hash (map cons params types)))
      (define code (resolve (sequence (body stmts env result))))
      `(define (,name ,@(map list params (map kind types))) ,(kind result) ,code)))
  (check-kernel
   (match procedures
     [(list `(define (,name (,params address) ...) void ,code))
      `(define (,name ,@params) ,code)]
     [_ `(#%procedures ,@procedures)])))
