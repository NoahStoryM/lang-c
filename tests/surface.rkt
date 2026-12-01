#lang racket/base
(require rackunit racket/string "../c/private/surface.rkt" "../c/interpreter.rkt"
         (prefix-in surface: "../examples/swap.rkt")
         (prefix-in handwritten: "../examples/swap-kernel.rkt")
         (prefix-in max2: "../examples/max2.rkt")
         (prefix-in max2-hand: "../examples/max2-kernel.rkt")
         (prefix-in wide: "../examples/add-wide.rkt")
         (prefix-in narrow: "../examples/add-narrow.rkt"))

(test-case "the surface module exports the handwritten kernel"
  (check-equal? surface:kernel handwritten:kernel)
  (define memory (bytes-copy #"abcdefghABCDEFGH"))
  (interpret! surface:kernel memory 0 8)
  (check-equal? memory #"ABCDEFGHabcdefgh")
  (interpret! surface:kernel memory 0 0)
  (check-equal? memory #"ABCDEFGHabcdefgh"))

(test-case "lowering wraps only multi-statement sequences in #%begin"
  (check-equal?
   (lower '((: copy (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (copy &a &b)
              (define tmp a)
              (set! b tmp))))
   '(define (copy a b)
      (#%let ([tmp (memory-ref a 8)])
        (memory-set! b tmp))))
  (check-equal?
   (lower '((: overwrite (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (overwrite &a &b)
              (set! a b)
              (define tmp a)
              (set! b tmp))))
   '(define (overwrite a b)
      (#%begin
        (memory-set! a (memory-ref b 8))
        (#%let ([tmp (memory-ref a 8)])
          (memory-set! b tmp))))))

(test-case "surface begin splices definitions and statements into the surrounding body"
  (check-equal?
   (lower '((: swap (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (swap &a &b)
              (begin
                (begin (define tmp a))
                (set! a b))
              (begin)
              (set! b tmp))))
   handwritten:kernel))

(test-case "max2! lowers to the handwritten branch and signed comparison"
  (check-equal? max2:kernel max2-hand:kernel)
  (check-equal?
   (lower '((: copy (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
            (define (copy &a &b)
              (define smaller? (< a b))
              (if smaller? (set! a b) (set! b a)))))
   '(define (copy a b)
      (#%let ([smaller? (s64le<? (memory-ref a 8) (memory-ref b 8))])
        (#%if smaller? (memory-set! a (memory-ref b 8)) (memory-set! b (memory-ref a 8)))))))

(test-case "surface contexts enforce Boolean and Int64"
  (define signature '(: copy (→ (Mutable-Box Int64) (Mutable-Box Int64) Void)))
  (for ([stmt (in-list '((if a (set! a b) (set! b a))
                         (set! a (< a b))
                         (if (< a (< a b)) (set! a b) (set! b a))))]
        [message (in-list '(#rx"expected Boolean, got Int64"
                            #rx"expected Int64, got Boolean"
                            #rx"expected Int64, got Boolean"))])
    (check-exn message (λ () (lower (list signature `(define (copy &a &b) ,stmt)))))))

(test-case "annotation, address binding and assignment errors occur during lowering"
  (define signature '(: copy (→ (Mutable-Box Int64) Void)))
  (for ([definition (in-list '((define (wrong &a) (set! a a))
                               (define (copy a) (set! a a))
                               (define (copy &a &b) (set! a b))
                               (define (copy &a) (define x a) (set! x a))
                               (define (copy &a) (set! a missing))
                               (define (copy &a) (begin))
                               (define (copy &a) (define x a) (begin))
                               (define (copy &a) (begin (define x a) (define x a)) (set! a x))))])
    (check-exn exn:fail:syntax? (λ () (lower (list signature definition))))))

(define (lower-add . body)
  (lower `((: add-wide! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int64) Void))
           (define (add-wide! &x &y &out) ,@body))))

(test-case "the assignment selects the width directly or through local names"
  (check-equal? wide:kernel
                '(define (add-wide! x y out)
                   (#%let ([tmp (s32le-add-wide (memory-ref x 4) (memory-ref y 4))])
                     (memory-set! out tmp))))
  (check-equal? (lower-add '(set! out (+ x y)))
                '(define (add-wide! x y out)
                   (memory-set! out (s32le-add-wide (memory-ref x 4) (memory-ref y 4)))))
  (check-equal? (lower-add '(define tmp (+ x y))
                           '(define alias tmp)
                           '(set! out alias))
                '(define (add-wide! x y out)
                   (#%let ([tmp (s32le-add-wide (memory-ref x 4) (memory-ref y 4))])
                     (#%let ([alias tmp])
                       (memory-set! out alias)))))
  (check-equal? narrow:kernel
                '(define (add-narrow! x y out)
                   (memory-set! out (s32le-add-wrap (memory-ref x 4) (memory-ref y 4))))))

(test-case "an unconstrained addition reports both signatures at its call"
  (check-exn
   (λ (e)
     (and (exn:fail:syntax? e)
          (regexp-match? #rx"ambiguous [+]" (exn-message e))
          (string-contains? (exn-message e) "(→ Int32 Int32 Int32)")
          (string-contains? (exn-message e) "(→ Int32 Int32 Int64)")
          (equal? (map syntax->datum (exn:fail:syntax-exprs e)) '((+ x y)))))
   (λ ()
     (lower #'((: add-wide! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int64) Void))
               (define (add-wide! &x &y &out)
                 (define tmp (+ x y))
                 (set! x y)))))))

(test-case "ann constrains the annotated expression and erases itself"
  (check-equal? (lower-add '(define tmp (ann (+ x y) Int64))
                           '(set! x y))
                '(define (add-wide! x y out)
                   (#%let ([tmp (s32le-add-wide (memory-ref x 4) (memory-ref y 4))])
                     (memory-set! x (memory-ref y 4)))))
  (check-equal? (lower-add '(define tmp (+ x y))
                           '(set! x (ann tmp Int32)))
                '(define (add-wide! x y out)
                   (#%let ([tmp (s32le-add-wrap (memory-ref x 4) (memory-ref y 4))])
                     (memory-set! x tmp)))))

(test-case "a local cannot have conflicting widths and no implicit conversion is used"
  (for ([uses (in-list '(((set! out tmp) (set! x tmp))
                         ((set! x tmp) (set! out tmp))))])
    (check-exn #rx"conflicting result types for [+]"
               (λ () (apply lower-add '(define tmp (+ x y)) uses))))
  (for ([uses (in-list '(((if tmp (set! x y) (set! y x)))
                         ((set! out tmp) (if tmp (set! x y) (set! y x)))))])
    (check-exn #rx"expected Boolean, but [+] returns Int32 or Int64"
               (λ () (apply lower-add '(define tmp (+ x y)) uses))))
  (check-exn #rx"expected Int64, got Int32" (λ () (lower-add '(set! out x))))
  (check-exn #rx"expected Int64, got Int32"
             (λ () (lower-add '(set! out (ann (+ x y) Int32)))))
  (check-exn #rx"expected Int32, got Int64" (λ () (lower-add '(set! out (+ x out))))))

(test-case "direct calls, value parameters and returns are checked statically"
  (define helpers
    '((: copy! (→ (Mutable-Box Int32) Int32 Void)) (define (copy! &a b) (set! a b))
      (: id (→ Int32 Int32)) (define (id a) a)))
  (for ([d (in-list
            '(((: f (→ Int64 Int32)) (define (f x) x))
              ((: f (→ Int64 Int64 Int32)) (define (f x y) (< x y)))
              ((: f (→ (Mutable-Box Int32) Int32)) (define (f &x) (copy! &x x)))
              ((: f (→ Int64 Int32)) (define (f x) (id x)))
              ((: f (→ Int32 Int32)) (define (f x) (id x x)))
              ((: f (→ Int32 Void)) (define (f x) (set! x x)))
              ((: f (→ Int32 Void)) (define (f x) (copy! &x x)))
              ((: f (→ (Mutable-Box Int64) Int32 Void)) (define (f &x y) (copy! &x y)))
              ((: f (→ (Mutable-Box Int32) Void)) (define (f &x) (copy! x x)))
              ((: f (→ Int32 Void)) (define (f x) (id x)))
              ((: f (→ Int32 Int32)) (define (f x) (f x)))))])
    (with-check-info (['definition d])
      (check-exn exn:fail:syntax? (λ () (lower (append helpers d)))))))

(test-case "reserved procedure names are rejected independently of arity"
  (for* ([name '(define begin set! if ann + <)] [params '((x) (x y))])
    (define types (map (λ (_) 'Int32) params))
    (check-exn #rx"reserved procedure name"
               (λ () (lower `((: ,name (→ ,@types Int32))
                              (define (,name ,@params) x)))))))
