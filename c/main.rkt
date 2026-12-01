#lang racket/base
(require "private/module.rkt"
         (for-syntax racket/base syntax/parse "private/expand.rkt" "private/surface.rkt"))
(provide (rename-out [surface-begin #%module-begin])
         (for-syntax ... _))

(define-syntax (surface-begin stx)
  (syntax-parse stx
    #:datum-literals (define-syntax syntax-rules)
    [(_ (~alt (define-syntax macro:id (syntax-rules . rules)) form) ...)
     #:with (sig def) #'(form ...)
     (with-syntax ([name (datum->syntax stx 'kernel)])
       #'(kernel-module/expr name (surface-program sig def)
           (define-syntax macro (surface-rule (syntax-rules . rules))) ...))]
    [_ (raise-syntax-error 'c "expected syntax-rules declarations, a signature and a procedure" stx)]))

(define-syntax (surface-program stx)
  (syntax-parse stx
    [(_ sig def)
     (define resolved (expand-procedure #'def))
     (define program (lower #`(sig #,resolved)))
     #`(quote #,program)]))
