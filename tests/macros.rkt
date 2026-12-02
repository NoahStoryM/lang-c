#lang racket/base
(require rackunit racket/list racket/string
         (prefix-in twice: "../examples/store-twice.rkt"))

;; Expand a same-module example with reader locations, including negative cases.
(define (load-surface source)
  (parameterize ([current-namespace (make-base-namespace)] [read-accept-reader #t])
    (define in (open-input-string source))
    (port-count-lines! in)
    (eval (read-syntax 'macro-example in))
    (dynamic-require ''anonymous-module 'kernel)))

(test-case "the printed names separate both rule locals from the caller"
  (check-equal?
   twice:kernel
   '(define (twice! x tmp wide)
      (#%let ([tmp.1 (s32le-add-wrap (memory-ref x 4) (memory-ref tmp 4))])
        (#%begin
          (memory-set! x tmp.1)
          (#%let ([tmp.2 (s32le-add-wide (memory-ref tmp 4) (memory-ref x 4))])
            (memory-set! wide tmp.2)))))))

(test-case "the user's rule names, templates, literals and ellipses use Racket bindings"
  (check-equal?
   (load-surface
    #<<SOURCE
#lang c
(define-syntax remember (syntax-rules () [(_ id rhs) (define id rhs)]))
(define-syntax kernel
  (syntax-rules ()
    [(_ dst a b next ...)
     (begin (remember saved (select tag a b)) (set! dst saved) next ...)]))
(: copy (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int32) Void))
(define (copy &x &tag &out)
  (remember saved x)
  (kernel out saved tag (set! out (select tag saved tag))))
(define-syntax select (syntax-rules (tag) [(_ tag a b) a] [(_ other a b) b]))
SOURCE
    )
   '(define (copy x tag out)
      (#%let ([saved (memory-ref x 4)])
        (#%let ([saved.1 saved])
          (#%begin (memory-set! out saved.1) (memory-set! out (memory-ref tag 4))))))))

(test-case "a template's free name cannot capture a caller location"
  (check-exn #rx"expected a bound value name"
             (λ ()
               (load-surface
                (string-append "#lang c\n"
                               "(define-syntax read-it (syntax-rules () [(_) tmp]))\n"
                               "(: f (→ (Mutable-Box Int64) Void))\n"
                               "(define (f &tmp) (set! tmp (read-it)))")))))

(test-case "ambiguous additions point to an argument or to the invocation that introduced them"
  (define (check-location rule use column)
    (define source
      (string-append "#lang c\n" rule "\n"
                     "(: f (→ (Mutable-Box Int32) (Mutable-Box Int32) Void))\n"
                     "(define (f &x &y)\n  " use "\n  (set! x y))"))
    (check-exn
     (λ (e)
       (and (exn:fail:syntax? e)
            (string-contains? (exn-message e) "ambiguous +")
            (string-contains? (exn-message e) "(→ Int32 Int32 Int32)")
            (string-contains? (exn-message e) "(→ Int32 Int32 Int64)")
            (let ([site (car (exn:fail:syntax-exprs e))])
              (and (eq? (syntax-source site) 'macro-example)
                   (= (syntax-line site) 5) (= (syntax-column site) column)))))
     (λ () (load-surface source))))
  (check-location "(define-syntax save (syntax-rules () [(_ arg) (define tmp arg)]))"
                  "(save (+ x y))" 8)
  (check-location "(define-syntax sum (syntax-rules () [(_ a b) (define tmp (+ a b))]))"
                  "(sum x y)" 2))

(test-case "repeated wildcards ignore independent arguments"
  (check-equal?
   (load-surface
    (string-append "#lang c\n"
                   "(define-syntax ignore-two (syntax-rules () [(_ _ _ dst rhs) (set! dst rhs)]))\n"
                   "(: f (→ (Mutable-Box Int32) (Mutable-Box Int32) Void))\n"
                   "(define (f &x &y) (ignore-two ignored (also ignored) x y))"))
   '(define (f x y) (memory-set! x (memory-ref y 4)))))

(test-case "expanded calls forward the caller's location and constrain branch returns"
  (check-equal?
   (load-surface
    #<<SOURCE
#lang c
(define-syntax pass (syntax-rules () [(_ dst rhs) (write! dst rhs)]))
(: write! (→ (Mutable-Box Int32) Int32 Void))
(define (write! &out val) (set! out val))
(: f (→ Boolean (Mutable-Box Int32) Int64))
(define (f flag &x)
  (pass &x x)
  (if flag (+ x x) (begin (+ x x) (begin)))
  (begin))
SOURCE
    )
   '(#%procedures
     (define (write! (out address) (val 4)) void (memory-set! out val))
     (define (f (flag boolean) (x address)) 8
       (#%begin
        (#%call write! x (memory-ref x 4))
        (#%if flag
              (#%return (s32le-add-wide (memory-ref x 4) (memory-ref x 4)))
              (#%return (s32le-add-wide (memory-ref x 4) (memory-ref x 4)))))))))

(test-case "procedure declarations cannot be hidden by a surface rule"
  (check-exn #rx"procedure name already bound to a surface rule"
             (λ () (load-surface
                    (string-append "#lang c\n(define-syntax f (syntax-rules () [(_ x) x]))\n"
                                   "(: f (→ Int32 Int32))\n(define (f x) x)")))))

(test-case "ampersand-prefixed lexical values retain their own binding"
  (define helper
    (string-append "#lang c\n(: copy! (→ (Mutable-Box Int32) Int32 Void))\n"
                   "(define (copy! &dst val) (set! dst val))\n"))
  (define header
    (string-append helper "(: entry (→ (Mutable-Box Int32) (Mutable-Box Int32) Void))\n"
                   "(define (entry &x &out) (define &x out) "))
  (check-equal?
   (last (load-surface (string-append header "(copy! &out &x))")))
   '(define (entry (x address) (out address)) void
      (#%let ([&x (memory-ref out 4)]) (#%call copy! out &x))))
  (check-exn #rx"expected a forwarded location"
             (λ () (load-surface (string-append header "(copy! &x x))")))))

(test-case "a macro-local &x and caller address &x can occur in the same call"
  (check-equal?
   (last
    (load-surface
     #<<SOURCE
#lang c
(define-syntax send!
  (syntax-rules () [(_ dst source) (begin (define &x source) (copy! dst &x))]))
(: copy! (→ (Mutable-Box Int32) Int32 Void))
(define (copy! &dst val) (set! dst val))
(: entry (→ (Mutable-Box Int32) (Mutable-Box Int32) Void))
(define (entry &x &y) (send! &x y))
SOURCE
     ))
   '(define (entry (x address) (y address)) void
      (#%let ([&x (memory-ref y 4)]) (#%call copy! x &x)))))
