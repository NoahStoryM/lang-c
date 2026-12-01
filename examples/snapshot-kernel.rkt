#lang c/kernel
(define (keep-old source replacement result)
  (#%let ([old (memory-ref source 3)])
    (#%begin
      (memory-set! source (memory-ref replacement 3))
      (memory-set! result old))))
