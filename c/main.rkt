#lang racket/base
(require "private/module.rkt"
         (for-syntax racket/base "private/surface.rkt"))
(provide (rename-out [surface-begin #%module-begin]))

(define-syntax (surface-begin stx)
  (syntax-case stx ()
    [(_ form ...)
     (with-handlers ([exn:fail? (lambda (e) (raise-syntax-error #f (exn-message e) stx))])
       (with-syntax ([program (datum->syntax stx (lower (syntax->datum #'(form ...))))]
                     [name (datum->syntax stx 'kernel)])
         #'(kernel-module name program)))]))
