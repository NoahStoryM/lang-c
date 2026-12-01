#lang racket/base
(require racket/match "private/kernel.rkt")
(provide emit-c)

;; The width belongs to the immutable value. A store has no width operand.
(struct snapshot (array width) #:transparent)
(struct comparison (left right) #:transparent)

(define s64le-helper
  #<<C
static int s64le_lt(const unsigned char left[8], const unsigned char right[8]) {
    /* Flip the sign bit so that negative values sort before nonnegative ones. */
    unsigned int high_left = left[7] ^ 0x80u;
    unsigned int high_right = right[7] ^ 0x80u;
    if (high_left != high_right) return high_left < high_right;
    for (size_t i = 7; i > 0; --i) {
        if (left[i - 1] != right[i - 1]) return left[i - 1] < right[i - 1];
    }
    return 0;
}
C
  )

(define (emit-c program [out (current-output-port)])
  (check-kernel program)
  (match-define `(define (,_ ,params ...) ,body) program)
  (define counter 0)
  (define needs-s64le-helper? #f)
  (define code (open-output-string))
  (define indent (make-parameter "    "))
  (define (line fmt . args)
    (apply fprintf code (string-append (indent) fmt "\n") args))
  (define (bounds p width)
    (line "if (!in_bounds(size, ~a, ~a)) return 0;" p width))
  (define (value expr env)
    (match expr
      [`(memory-ref ,p ,n)
       (define addr (hash-ref env p))
       (define array (format "v~a" counter))
       (set! counter (add1 counter))
       (bounds addr n)
       ;; C11 arrays need a positive extent even for the empty snapshot.
       (line "unsigned char ~a[~a];" array (max 1 n))
       (line "memcpy(~a, memory + ~a, ~a);" array addr n)
       (snapshot array n)]
      [`(s64le<? ,left ,right)
       ;; Read both operands now. The pure comparison can wait until its use.
       (comparison (snapshot-array (value left env))
                   (snapshot-array (value right env)))]
      [x (hash-ref env x)]))
  (define (branch stmt env)
    (parameterize ([indent (string-append (indent) "    ")])
      (statement stmt env)))
  (define (statement stmt env)
    (match stmt
      [`(memory-set! ,p ,rhs)
       (match-define (snapshot array width) (value rhs env))
       (define addr (hash-ref env p))
       (bounds addr width)
       (line "memcpy(memory + ~a, ~a, ~a);" addr array width)]
      [`(#%begin ,stmts ...)
       (for ([s (in-list stmts)]) (statement s env))]
      [`(#%let ([,x ,rhs]) ,nested)
       (statement nested (hash-set env x (value rhs env)))]
      [`(#%if ,test ,consequent ,alternate)
       (match-define (comparison left right) (value test env))
       (set! needs-s64le-helper? #t)
       (line "if (s64le_lt(~a, ~a)) {" left right)
       (branch consequent env)
       (line "} else {")
       (branch alternate env)
       (line "}")]))
  (line "if (count != ~a) return 0;" (length params))
  ;; Bind caller offsets once, before any store into the supplied region.
  (line "size_t p[~a];" (length params))
  (line "memcpy(p, args, sizeof p);")
  (define env (for/hash ([p (in-list params)] [i (in-naturals)])
                (values p (format "p[~a]" i))))
  (statement body env)
  (line "return 1;")
  (display "#include <limits.h>\n#include <stddef.h>\n#include <string.h>\n\n" out)
  (display "_Static_assert(CHAR_BIT == 8, \"c/kernel requires octets\");\n\n" out)
  (display "static int in_bounds(size_t size, size_t offset, size_t width) {\n" out)
  (display "    return offset <= size && width <= size - offset;\n}\n\n" out)
  (when needs-s64le-helper? (fprintf out "~a\n\n" s64le-helper))
  (display "int lc_run(unsigned char *memory, size_t size,\n" out)
  (display "           const size_t *args, size_t count) {\n" out)
  (display (get-output-string code) out)
  (display "}\n" out))

(module+ main
  (require racket/cmdline)
  (command-line #:args (source)
    (emit-c (dynamic-require (path->complete-path source) 'kernel))))
