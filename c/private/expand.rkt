#lang racket/base
(require racket/match syntax/parse)
(provide (struct-out surface-rule) expand-procedure)

;; Only user rules registered by the module front end are transformers here.
(struct surface-rule (transform))

(define (expand-procedure proc)
  ;; Keep the actual source of each pattern argument through substitution.
  ;; A form constructed by a template inherits the nearest invoking site.
  (define source-key (gensym 'source))
  (define (mark-source stx)
    (define items (syntax->list stx))
    (syntax-property (if items (datum->syntax stx (map mark-source items) stx stx) stx)
                     source-key stx))
  (define used (make-hasheq))
  (define ctx (syntax-local-make-definition-context))
  (define (binding id ctx)
    (syntax-local-value id (λ () #f) ctx))
  ;; A lexical binding's transformer-phase value is its printable kernel name.
  ;; Racket resolves scopes both for these lookups and for syntax-rules literals.
  (define (bind! id ctx)
    (define binder (syntax-local-identifier-as-binding id ctx))
    (when (symbol? (binding binder ctx))
      (raise-syntax-error 'c "duplicate binding" id))
    (define base (syntax-e binder))
    (define name
      (let loop ([i 0])
        (define candidate (if (zero? i) base (string->symbol (format "~a.~a" base i))))
        (if (or (hash-has-key? used candidate) (memq candidate '(+ <)))
            (loop (add1 i))
            candidate)))
    (hash-set! used name #t)
    (syntax-local-bind-syntaxes (list binder) #`(quote #,name) ctx)
    name)
  (define (address-name id)
    (match (regexp-match #rx"^&(.+)$" (symbol->string (syntax-e id)))
      [(list _ stem) (datum->syntax id (string->symbol stem) id)]
      [_ #f]))
  (define (prefixed name) (string->symbol (format "&~a" name)))
  (define (reference id ctx)
    (define name (binding id ctx))
    (unless (symbol? name) (raise-syntax-error 'c "expected a bound value name" id))
    (datum->syntax id name id))
  (define (walk form ctx [call #f])
    (define site (or (syntax-property form source-key) call form))
    (define (rebuild items) (datum->syntax form items site))
    (define (sub x) (walk x ctx call))
    (define (branch x)
      (define child (syntax-local-make-definition-context ctx))
      (walk (internal-definition-context-add-scopes child x) child call))
    (syntax-parse form
      [x:id
       (define exact (binding #'x ctx))
       (cond [(symbol? exact) (datum->syntax form exact site)]
             [(address-name #'x)
              => (λ (location)
                   ;; Keep the resolved address distinct from a same-spelled
                   ;; snapshot even after the type checker erases syntax scopes.
                   (syntax-property form 'c:forwarded-address
                                    (syntax-e (reference location ctx))))]
             [else (raise-syntax-error 'c "expected a bound value name" form)])]
      [(head:id . args)
       (define head-binding (binding #'head ctx))
       (cond
         [(surface-rule? head-binding)
          (walk (syntax-local-apply-transformer (surface-rule-transform head-binding) #'head
                                                'expression ctx form)
                ctx site)]
         [(and (symbol? head-binding) (memq (syntax-e #'head) '(+ <)))
          (raise-syntax-error 'c (format "expected ~a to name the ~a operator" (syntax-e #'head)
                                         (if (eq? (syntax-e #'head) '+) "addition" "comparison"))
                              site)]
         [(and (symbol? head-binding)
               (not (memq (syntax-e #'head) '(define begin set! if ann))))
          (raise-syntax-error 'c "value binding cannot be called" site)]
         [else
          (syntax-parse form
            #:datum-literals (define if ann)
            [(define x:id rhs)
             (define rhs* (sub #'rhs))
             (rebuild (list #'define (bind! #'x ctx) rhs*))]
            [(if test yes no) (rebuild (list #'if (sub #'test) (branch #'yes) (branch #'no)))]
            [(ann arg type) (rebuild (list #'ann (sub #'arg) #'type))]
            ;; All other operands share the current context, including the
            ;; statements of a spliced begin and the target of a set!.
            [(_ arg ...) (rebuild (cons #'head (map sub (syntax->list #'(arg ...)))))]
            [_ (raise-syntax-error 'c "unknown or malformed surface form" site)])])]
      [_ (raise-syntax-error 'c "expected a surface form" site)]))
  (syntax-parse (internal-definition-context-add-scopes ctx (mark-source proc))
    [((~datum define) (name:id param:id ...) stmt ...+)
     (when (surface-rule? (binding #'name ctx))
       (raise-syntax-error 'c "procedure name already bound to a surface rule" #'name))
     (define params
       (for/list ([arg (in-list (syntax->list #'(param ...)))])
         (define location (address-name arg))
         (if location (prefixed (bind! location ctx)) (bind! arg ctx))))
     #`(define (name #,@params) #,@(map (λ (s) (walk s ctx)) (syntax->list #'(stmt ...))))]
    [_ (raise-syntax-error 'c "expected a procedure definition" proc)]))
