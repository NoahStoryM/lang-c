#lang racket/base
(require racket/pretty)
(provide kernel-module)

;; The language front ends supply the use-site identifier for the export.
(define-syntax-rule (kernel-module name program)
  (#%plain-module-begin
   (define name 'program)
   (provide name)
   (module+ main
     (displayln "#lang c/kernel")
     (pretty-write name))))
