#lang racket/base
(require "private/module.rkt"
         (for-syntax racket/base "private/surface.rkt"))
(provide (rename-out [surface-begin #%module-begin]))

(define-syntax (surface-begin stx)
  (syntax-case stx ()
    [(_ sig def)
     (with-handlers ([exn:fail:syntax? (λ (e) (raise-syntax-error #f (exn-message e) stx))])
       (with-syntax ([program (datum->syntax stx (lower (syntax->datum #'(sig def))))]
                     [name (datum->syntax stx 'kernel)])
         #'(kernel-module name program)))]
    [_ (raise-syntax-error #f "expected a signature and a procedure definition" stx)]))
