#lang racket/base
(require c/interpreter racket/cmdline racket/port)

(command-line
 #:args (source . offsets)
 (define kernel (dynamic-require (path->complete-path source) 'kernel))
 (define memory (port->bytes))
 (define status
   (with-handlers ([exn:fail:contract?
                    (λ (e)
                      (unless (regexp-match? #rx"out-of-bounds memory access" (exn-message e))
                        (raise e))
                      1)])
     (apply interpret! kernel memory (map string->number offsets))
     0))
 (write-bytes memory)
 (exit status))
