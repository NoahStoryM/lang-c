#lang racket/base
(require racket/list racket/match racket/string "private/kernel.rkt")
(provide emit-c)

;; The width belongs to the immutable value. A store has no width operand.
(struct snapshot (array width) #:transparent)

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

(define s32le-add-helper
  #<<C
static void s32le_add(unsigned char *result, size_t width,
                      const unsigned char left[4], const unsigned char right[4]) {
    unsigned int left_extension = (left[3] & 0x80u) ? 0xffu : 0u;
    unsigned int right_extension = (right[3] & 0x80u) ? 0xffu : 0u;
    unsigned int carry = 0;
    /* A four-byte result discards the carry. An eight-byte result adds the sign extensions. */
    for (size_t i = 0; i < width; ++i) {
        unsigned int sum = (i < 4 ? left[i] : left_extension)
                         + (i < 4 ? right[i] : right_extension) + carry;
        result[i] = (unsigned char)(sum & 0xffu);
        carry = sum >> 8;
    }
}
C
  )

(define (emit-c program [out (current-output-port)])
  (check-kernel program)
  (define defs (procedures program))
  (define entry (last defs))
  (define table (for/hash ([p defs]) (values (proc-name p) p)))
  (define c-names (for/hash ([p defs] [i (in-naturals)]) (values (proc-name p) (format "lc_p~a" i))))
  (define needed (make-hasheq))
  (define pending '())
  (define needs-bounds? #f)
  (define counter 0)
  (define needs-s64le-helper? #f)
  (define needs-s32le-add-helper? #f)
  (define code (open-output-string))
  (define indent (make-parameter "    "))
  (define (line fmt . args)
    (apply fprintf code (string-append (indent) fmt "\n") args))
  (define (bounds p width)
    (set! needs-bounds? #t)
    (line "if (!in_bounds(size, ~a, ~a)) return 0;" p width))
  (define (make-snapshot width)
    (define array (format "v~a" counter))
    (set! counter (add1 counter))
    ;; C11 arrays need a positive extent even for the empty snapshot.
    (line "unsigned char ~a[~a];" array (max 1 width))
    (snapshot array width))
  (define (make-boolean)
    (define id (format "b~a" counter))
    (set! counter (add1 counter))
    (line "int ~a;" id)
    id)
  (define (value expr env)
    (match expr
      [`(memory-ref ,p ,n)
       (define addr (hash-ref env p))
       (bounds addr n)
       (define saved (make-snapshot n))
       (line "memcpy(~a, memory + ~a, ~a);" (snapshot-array saved) addr n)
       saved]
      [`(s64le<? ,left ,right)
       (define l (value left env))
       (define r (value right env))
       (set! needs-s64le-helper? #t)
       (define id (make-boolean))
       (line "~a = s64le_lt(~a, ~a);" id (snapshot-array l) (snapshot-array r))
       (line "(void)~a;" id)
       id]
      [`(#%call ,name ,args ...) (emit-call name args env)]
      [`(,op ,left ,right) #:when (addition-width op)
       (define left-array (snapshot-array (value left env)))
       (define right-array (snapshot-array (value right env)))
       (define width (addition-width op))
       (define result (make-snapshot width))
       (set! needs-s32le-add-helper? #t)
       (line "s32le_add(~a, ~a, ~a, ~a);" (snapshot-array result) width left-array right-array)
       result]
      [x (hash-ref env x)]))
  ;; Emit effectful operands in source order. The C argument list contains
  ;; only saved values and offsets.
  (define (emit-call name args env)
    (define p (hash-ref table name))
    (define operands
      (for/list ([arg args] [kind (proc-kinds p)])
        (if (eq? kind 'address) (hash-ref env arg) (value arg env))))
    (invoke p operands))
  (define (invoke p operands)
    (define kind (proc-result p))
    (define result
      (case kind
        [(void) #f]
        [(boolean) (make-boolean)]
        [else (make-snapshot kind)]))
    (define args
      (append (list "memory" "size")
              (for/list ([v operands]) (if (snapshot? v) (snapshot-array v) v))
              (cond [(snapshot? result) (list (snapshot-array result))]
                    [result (list (string-append "&" result))]
                    [else '()])))
    (unless (hash-ref needed (proc-name p) #f)
      (hash-set! needed (proc-name p) #t)
      (set! pending (cons p pending)))
    (line "if (!~a(~a)) return 0;" (hash-ref c-names (proc-name p)) (string-join args ", "))
    result)
  (define (branch stmt env)
    (parameterize ([indent (string-append (indent) "    ")])
      (statement stmt env)))
  (define (statement stmt env)
    (match stmt
      [`(#%call ,name ,args ...) (emit-call name args env)]
      [`(#%return ,expr)
       (define v (value expr env))
       (if (snapshot? v)
           (line "memcpy(result, ~a, ~a);" (snapshot-array v) (snapshot-width v))
           (line "*result = ~a;" v))]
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
       (line "if (~a) {" (value test env))
       (branch consequent env)
       (line "} else {")
       (branch alternate env)
       (line "}")]))
  (define (signature p)
    (define params
      (for/list ([kind (proc-kinds p)] [i (in-naturals)])
        (format "~a p~a" (case kind [(address) "size_t"] [(boolean) "int"]
                                  [else "const unsigned char *"]) i)))
    (define result
      (case (proc-result p) [(void) '()] [(boolean) '("int *result")] [else '("unsigned char *result")]))
    (format "static int ~a(~a)" (hash-ref c-names (proc-name p))
            (string-join (append '("unsigned char *memory" "size_t size") params result) ", ")))
  (define count (+ (length (proc-params entry)) (if (eq? (proc-result entry) 'void) 0 1)))
  (fprintf code "int lc_run(unsigned char *memory, size_t size, const size_t *args, size_t count) {\n")
  (line "if (count != ~a) return 0;" count)
  (if (zero? count)
      (line "(void)args;")
      (begin (line "size_t p[~a];" count) (line "memcpy(p, args, sizeof p);")))
  (define host-args
    (for/list ([k (proc-kinds entry)] [i (in-naturals)])
      (define addr (format "p[~a]" i))
      (case k
        [(address) addr]
        [else
         (define saved (value `(memory-ref arg ,(if (eq? k 'boolean) 1 k)) (hash 'arg addr)))
         (if (eq? k 'boolean) (format "(~a[0] != 0)" (snapshot-array saved)) saved)])))
  (define result (invoke entry host-args))
  (when result
    (define dst (format "p[~a]" (sub1 count)))
    (cond [(snapshot? result)
           (bounds dst (snapshot-width result))
           (line "memcpy(memory + ~a, ~a, ~a);" dst (snapshot-array result) (snapshot-width result))]
          [else (bounds dst 1) (line "memory[~a] = (unsigned char)~a;" dst result)]))
  (line "return 1;")
  (display "}\n" code)
  ;; Emit only reachable helpers, with prototypes so forward calls work.
  (let loop ()
    (unless (null? pending)
      (define p (car pending))
      (set! pending (cdr pending))
      (fprintf code "\n~a {\n" (signature p))
      (line "(void)memory; (void)size;")
      (define env
        (for/hash ([name (proc-params p)] [k (proc-kinds p)] [i (in-naturals)])
          (define arg (format "p~a" i))
          (line "(void)~a;" arg)
          (values name (if (number? k) (snapshot arg k) arg))))
      (statement (proc-body p) env)
      (line "return 1;")
      (display "}\n" code)
      (loop)))
  (display "#include <limits.h>\n#include <stddef.h>\n#include <string.h>\n\n" out)
  (display "_Static_assert(CHAR_BIT == 8, \"c/kernel requires octets\");\n\n" out)
  (when needs-bounds?
    (display "static int in_bounds(size_t size, size_t offset, size_t width) {\n" out)
    (display "    return offset <= size && width <= size - offset;\n}\n\n" out))
  (when needs-s64le-helper? (fprintf out "~a\n\n" s64le-helper))
  (when needs-s32le-add-helper? (fprintf out "~a\n\n" s32le-add-helper))
  (for ([p defs] #:when (hash-ref needed (proc-name p) #f))
    (fprintf out "~a;\n" (signature p)))
  (display (get-output-string code) out))

(module+ main
  (require racket/cmdline)
  (command-line #:args (source)
    (emit-c (dynamic-require (path->complete-path source) 'kernel))))
