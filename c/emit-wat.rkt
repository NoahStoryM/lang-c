#lang racket/base
(require racket/list racket/match racket/pretty "private/kernel.rkt")
(provide emit-wat)

;; Each snapshot in this experiment fits into a single i32, with its kernel
;; width tracked at emission time. Addresses use unsigned wasm32 offsets.
(struct slot (id kind) #:transparent)
(define (id prefix n) (string->symbol (format "$~a~a" prefix n)))

(define (access-helper write? width)
  (define ptr '(local.get $p))
  (define val '(local.get $v))
  (define op (if write? 'write 'read))
  (define instructions
    (cond
      [(= width 3)
       (if write?
           `((i32.store16 ,ptr ,val)
             (i32.store8 offset=2 ,ptr (i32.shr_u ,val (i32.const 16))))
           `((i32.or (i32.load16_u ,ptr)
                     (i32.shl (i32.load8_u offset=2 ,ptr) (i32.const 16)))))]
      [write? (list (list (case width [(1) 'i32.store8] [(2) 'i32.store16] [(4) 'i32.store])
                          ptr val))]
      [else (list (list (case width [(1) 'i32.load8_u] [(2) 'i32.load16_u] [(4) 'i32.load])
                        ptr))]))
  `(func ,(id op width) (param $size i32) (param $p i32)
         ,(if write? '(param $v i32) '(result i32))
         (call $check (local.get $size) ,ptr (i32.const ,width))
         ,@instructions))

(define (emit-wat program [out (current-output-port)])
  (check-kernel program)
  (define defs (procedures program))
  (define entry (last defs))
  (define names (for/hash ([p defs] [i (in-naturals)]) (values (proc-name p) (id 'f i))))
  (define results (for/hash ([p defs]) (values (proc-name p) (proc-result p))))
  (define reads (make-hasheqv))
  (define writes (make-hasheqv))
  (define (unsupported what)
    (raise-user-error 'emit-wat "unsupported in the WAT experiment: ~s" what))
  (unless (and (andmap (λ (k) (eq? k 'address)) (proc-kinds entry))
               (eq? (proc-result entry) 'void))
    (unsupported "entry must have address parameters and a void result"))

  (define (function p)
    (unless (and (andmap (λ (k) (member k '(address 4))) (proc-kinds p))
                 (member (proc-result p) '(void 4)))
      (unsupported (list 'signature (proc-name p) (proc-kinds p) (proc-result p))))
    (define locals '())
    (define (get env x) `(local.get ,(slot-id (hash-ref env x))))
    (define (call name args env)
      ;; A folded call evaluates its operands left to right. An earlier read
      ;; is already an i32 on the operand stack when a later call writes.
      `(call ,(hash-ref names name) (local.get $size)
             ,@(for/list ([a args]) (define-values (expr kind) (value a env)) expr)))
    (define (value rhs env)
      (match rhs
        [`(memory-ref ,x ,n)
         (unless (<= 1 n 4) (unsupported rhs))
         (hash-set! reads n #t)
         (values `(call ,(id 'read n) (local.get $size) ,(get env x)) n)]
        [`(#%call ,name ,args ...) (values (call name args env) (hash-ref results name))]
        [(? symbol? x) (values (get env x) (slot-kind (hash-ref env x)))]
        [_ (unsupported rhs)]))
    (define (body stmt env)
      (match stmt
        [`(memory-set! ,p ,rhs)
         (define-values (expr width) (value rhs env))
         (hash-set! writes width #t)
         (list `(call ,(id 'write width) (local.get $size) ,(get env p) ,expr))]
        [`(#%begin ,stmts ...) (append-map (λ (s) (body s env)) stmts)]
        [`(#%let ([,x ,rhs]) ,nested)
         (define-values (expr kind) (value rhs env))
         (define local (id 'v (length locals)))
         (set! locals (cons `(local ,local i32) locals))
         (cons `(local.set ,local ,expr) (body nested (hash-set env x (slot local kind))))]
        [`(#%return ,rhs)
         (define-values (expr kind) (value rhs env))
         (list `(return ,expr))]
        [`(#%call ,name ,args ...) (list (call name args env))]
        [_ (unsupported stmt)]))
    (define args (for/list ([k (proc-kinds p)] [i (in-naturals)]) (slot (id 'a i) k)))
    (define instructions (body (proc-body p) (make-immutable-hash (map cons (proc-params p) args))))
    `(func ,(hash-ref names (proc-name p)) (param $size i32)
           ,@(for/list ([a args]) `(param ,(slot-id a) i32))
           ,@(if (eq? 'void (proc-result p)) '() '((result i32)))
           ,@(reverse locals) ,@instructions))

  (define functions (map function defs))
  (define args (for/list ([p (proc-params entry)] [i (in-naturals)]) (id 'a i)))
  (define wat
    `(module
      (memory (export "memory") 1 1)
      (func $check (param $size i32) (param $p i32) (param $width i32)
            (if (i64.gt_u (i64.add (i64.extend_i32_u (local.get $p))
                                   (i64.extend_i32_u (local.get $width)))
                          (i64.extend_i32_u (local.get $size)))
                (then (unreachable))))
      ,@(for/list ([n (sort (hash-keys reads) <)]) (access-helper #f n))
      ,@(for/list ([n (sort (hash-keys writes) <)]) (access-helper #t n))
      ,@functions
      (func (export "run") (param $size i32) ,@(for/list ([a args]) `(param ,a i32))
            (if (i32.gt_u (local.get $size) (i32.const 65536)) (then (unreachable)))
            (call ,(hash-ref names (proc-name entry)) (local.get $size)
                  ,@(for/list ([a args]) `(local.get ,a))))))
  (parameterize ([pretty-print-current-style-table
                  (pretty-print-extend-style-table #f '(module func) '(begin lambda))])
    (pretty-write wat out)))

(module+ main
  (require racket/cmdline)
  (command-line #:args (source)
    (emit-wat (dynamic-require (path->complete-path source) 'kernel))))
