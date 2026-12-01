#lang racket/base
(require "private/module.rkt"
         (for-syntax racket/base racket/list syntax/parse "private/expand.rkt" "private/surface.rkt"))
(provide (rename-out [surface-begin #%module-begin])
         (for-syntax ... _))

(define-syntax (surface-begin stx)
  (syntax-parse stx
    #:datum-literals (define-syntax syntax-rules)
    [(_ (~alt (define-syntax macro:id (syntax-rules . rules)) form) ...)
     (with-syntax ([name (datum->syntax stx 'kernel)])
       #'(kernel-module/expr name (surface-program form ...)
           (define-syntax macro (surface-rule (syntax-rules . rules))) ...))]
    [_ (raise-syntax-error 'c "expected syntax-rules declarations, a signature and a procedure" stx)]))

(define-syntax (surface-program stx)
  (syntax-parse stx
    [(_ (~seq sig def) ...+)
     (define resolved (map expand-procedure (syntax->list #'(def ...))))
     (define program (lower (datum->syntax stx (append-map list (syntax->list #'(sig ...)) resolved))))
     #`(quote #,program)]))
