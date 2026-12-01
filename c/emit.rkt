#lang racket/base
(require racket/match "private/kernel.rkt")
(provide emit-c)

;; The width belongs to the immutable value. A store has no width operand.
(struct snapshot (array width) #:transparent)

(define (emit-c program [out (current-output-port)])
  (check-kernel program)
  (match-define (list 'define (cons _ params) body ...) program)
  (define counter 0)
  (define (line fmt . args) (apply fprintf out (string-append "    " fmt "\n") args))
  (define (bounds p width)
    (line "if (!in_bounds(size, ~a, ~a)) return 0;" p width))
  (define (value expr env)
    (match expr
      [(list 'memory-ref p n)
       (define addr (hash-ref env p))
       (define array (format "v~a" counter))
       (set! counter (add1 counter))
       (bounds addr n)
       ;; C11 arrays need a positive extent even for the empty snapshot.
       (line "unsigned char ~a[~a];" array (max 1 n))
       (line "memcpy(~a, memory + ~a, ~a);" array addr n)
       (snapshot array n)]
      [x (hash-ref env x)]))
  (define (statement stmt env)
    (match stmt
      [(list 'memory-set! p rhs)
       (match-define (snapshot array width) (value rhs env))
       (define addr (hash-ref env p))
       (bounds addr width)
       (line "memcpy(memory + ~a, ~a, ~a);" addr array width)]
      [(list '#%let (list (list x rhs)) nested ...)
       (define extended (hash-set env x (value rhs env)))
       (for ([s (in-list nested)]) (statement s extended))]))
  (display "#include <limits.h>\n#include <stddef.h>\n#include <string.h>\n\n" out)
  (display "_Static_assert(CHAR_BIT == 8, \"c/kernel requires octets\");\n\n" out)
  (display "static int in_bounds(size_t size, size_t offset, size_t width) {\n" out)
  (line "return offset <= size && width <= size - offset;")
  (display "}\n\nint lc_run(unsigned char *memory, size_t size,\n" out)
  (display "           const size_t *args, size_t count) {\n" out)
  (line "if (count != ~a) return 0;" (length params))
  ;; Bind caller offsets once, before any store into the supplied region.
  (line "size_t p[~a];" (length params))
  (line "memcpy(p, args, sizeof p);")
  (define env (for/hash ([p (in-list params)] [i (in-naturals)])
                (values p (format "p[~a]" i))))
  (for ([s (in-list body)]) (statement s env))
  (line "return 1;")
  (display "}\n" out))

(module+ main
  (require racket/cmdline)
  (command-line #:args (source)
    (emit-c (dynamic-require (path->complete-path source) 'kernel))))
