#lang racket/base
(require racket/pretty)
(provide kernel-module kernel-module/expr)

;; The language front ends supply the use-site identifier for the export.
(define-syntax-rule (kernel-module name program)
  (kernel-module/expr name 'program))

(define-syntax-rule (kernel-module/expr name expr declaration ...)
  (#%plain-module-begin
   declaration ...
   (define result expr)
   (provide (rename-out [result name]))
   (module+ main
     (displayln "#lang c/kernel")
     (pretty-write result))))
