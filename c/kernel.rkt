#lang racket/base
(require "private/module.rkt"
         (for-syntax racket/base "private/kernel.rkt"))
(provide (rename-out [kernel-begin #%module-begin]))

(define-syntax (kernel-begin stx)
  (syntax-case stx ()
    [(_ form)
     (with-handlers ([exn:fail:syntax? (λ (e) (raise-syntax-error #f (exn-message e) #'form))])
       (check-kernel (syntax->datum #'form))
       (with-syntax ([name (datum->syntax stx 'kernel)])
         #'(kernel-module name form)))]
    [_ (raise-syntax-error #f "expected one kernel procedure definition" stx)]))
