#lang racket/base
(require file/sha1 rackunit racket/file racket/port racket/runtime-path racket/system
         "../c/emit.rkt" "../c/interpreter.rkt" "../c/private/surface.rkt"
         (prefix-in hand: "../examples/swap-kernel.rkt")
         (prefix-in surface: "../examples/swap.rkt")
         (prefix-in snapshot: "../examples/snapshot-kernel.rkt")
         (prefix-in max2: "../examples/max2.rkt")
         (prefix-in branch: "../examples/branch-probe.rkt")
         (prefix-in wide: "../examples/add-wide.rkt")
         (prefix-in narrow: "../examples/add-narrow.rkt"))

(define-runtime-path driver "driver.c")
(define cc (or (find-executable-path "cc") (raise-user-error 'compiled "cc required on PATH")))
(struct trial (label initial offsets expected success?) #:transparent)
(define (words . ns)
  (apply bytes-append (map (λ (n) (integer->integer-bytes n 8 #t #f)) ns)))
(define (words32 . ns)
  (apply bytes-append (map (λ (n) (integer->integer-bytes n 4 #t #f)) ns)))
(define swaps
  (list (trial "distinct" (words 3 7) '(0 8) (words 7 3) #t)
        (trial "same" (words 3) '(0 0) (words 3) #t)
        (trial "overlap" #"!abcdefghijkl?" '(1 5) #"!efghabcdefgh?" #t)))
(define snapshots
  (list (trial "snapshot" #"oldNEW...!" '(0 3 6) #"NEWNEWold!" #t)
        (trial "late bounds failure" #"oldNEW...!" '(0 3 9) #"NEWNEW...!" #f)))
(define maxima
  (list (trial "negative first" (words -1 0 42) '(0 8 16) (words -1 0 0) #t)
        (trial "negative second" (words 0 -1 42) '(0 8 16) (words 0 -1 0) #t)
        (trial "unaligned output aliases a"
               (bytes-append #"!" (words -1 0) #"?") '(1 9 1)
               (bytes-append #"!" (words 0 0) #"?") #t)
        (trial "little-endian numeric order" (words 1 256 42) '(0 8 16) (words 1 256 256) #t)
        (trial "negative magnitude order" (words -9223372036854775808 -1 42) '(0 8 16)
               (words -9223372036854775808 -1 -1) #t)))
(define branches
  (list (trial "unselected out-of-bounds read" (words -1 0) '(0 8 16) (words 0 0) #t)
        (trial "selected out-of-bounds read" (words 7 3) '(0 8 16) (words 7 7) #f)
        (trial "equal values select the false branch" (words 3 3) '(0 8 16) (words 3 3) #f)))

(define (check-machine label kernel cases)
  (define dir (make-temporary-file "lang-c~a" 'directory))
  (dynamic-wind
    void
    (λ ()
      (define source (build-path dir "generated.c"))
      (define exe (build-path dir "run"))
      (call-with-output-file source (λ (out) (emit-c kernel out)))
      (unless (system* cc "-std=c11" "-O2" "-Wall" "-Wextra" "-Werror" "-pedantic"
                       source driver "-o" exe)
        (raise-user-error 'compiled "failed to build ~a" label))
      (for ([t (in-list cases)])
        (check-trial label kernel exe t)))
    (λ () (delete-directory/files dir))))

(define (check-trial label kernel exe t)
  (define initial (trial-initial t))
  (define offsets (trial-offsets t))
  (define memory (bytes-copy initial))
  (define output (open-output-bytes))
  (with-check-info (['program label] ['case (trial-label t)])
    (if (trial-success? t)
        (apply interpret! kernel memory offsets)
        (check-exn (λ (e)
                     (and (exn:fail:contract? e)
                          (regexp-match? #rx"out-of-bounds memory access" (exn-message e))))
                   (λ () (apply interpret! kernel memory offsets))))
    (check-equal? memory (trial-expected t))
    (define status
      (parameterize ([current-input-port (open-input-bytes initial)]
                     [current-output-port output])
        (apply system*/exit-code exe (map number->string offsets))))
    (check-equal? status (if (trial-success? t) 0 1))
    (check-equal? (get-output-bytes output) memory)
    (printf "~a / ~a => ~a\n" label (trial-label t) (bytes->hex-string memory))))

(test-case "handwritten swap in C" (check-machine 'handwritten hand:kernel swaps))
(test-case "surface swap in C" (check-machine 'surface surface:kernel swaps))
(test-case "saved byte value in C" (check-machine 'probe snapshot:kernel snapshots))
(test-case "signed little-endian max2! in C" (check-machine 'max2 max2:kernel maxima))
(test-case "only the selected branch runs in C" (check-machine 'branch branch:kernel branches))
(test-case "addition widens signed inputs in C"
  (define max+1 (words32 2147483647 1))
  (define min-1 (words32 -2147483648 -1))
  (check-machine 'wide wide:kernel
                 (list (trial "positive overflow of Int32"
                              (bytes-append max+1 (words 42)) '(0 4 8)
                              (bytes-append max+1 (words 2147483648)) #t)
                       (trial "negative operands are sign-extended"
                              (bytes-append min-1 (words 42)) '(0 4 8)
                              (bytes-append min-1 (words -2147483649)) #t))))
(test-case "addition wraps and stores only four bytes in C"
  (check-machine 'narrow narrow:kernel
                 (list (trial "positive wrap leaves trailing bytes"
                              (bytes-append (words32 2147483647 1 42) #"tail") '(0 4 8)
                              (bytes-append (words32 2147483647 1 -2147483648) #"tail") #t)
                       (trial "negative wrap leaves trailing bytes"
                              (bytes-append (words32 -2147483648 -1 42) #"tail") '(0 4 8)
                              (bytes-append (words32 -2147483648 -1 2147483647) #"tail") #t))))
(test-case "a local addition is evaluated before later writes in C"
  (define program
    (lower '((: add-saved! (→ (Mutable-Box Int32) (Mutable-Box Int32) (Mutable-Box Int64) Void))
             (define (add-saved! &x &y &out)
               (define tmp (+ x y))
               (set! x y)
               (set! out tmp)))))
  (check-machine 'saved-add program
                 (list (trial "sum survives overwriting x"
                              (bytes-append (words32 2147483647 1) (words 42)) '(0 4 8)
                              (bytes-append (words32 1 1) (words 2147483648)) #t))))
(test-case "ann selects a width for an unused local in C"
  (define program
    (lower '((: annotated (→ (Mutable-Box Int32) (Mutable-Box Int32) Void))
             (define (annotated &x &y)
               (define tmp (ann (+ x y) Int64))
               (set! x y)))))
  (check-machine 'annotated program
                 (list (trial "explicit width" (words32 -2 1) '(0 4) (words32 1 1) #t))))
(test-case "a saved condition uses the snapshots from its binding"
  (define program
    '(define (saved-test a b out)
       (#%let ([test (s64le<? (memory-ref a 8) (memory-ref b 8))])
         (#%begin
           (memory-set! a (memory-ref out 8))
           (#%if test
             (memory-set! out (memory-ref b 8))
             (memory-set! out (memory-ref a 8)))))))
  (check-machine 'saved-test program
                 (list (trial "comparison before overwriting a"
                              (words -1 0 42) '(0 8 16) (words 42 0 0) #t))))
(test-case "empty read at the end of the region"
  (check-machine 'empty '(define (f p) (memory-set! p (memory-ref p 0)))
                 (list (trial "at end" #"!" '(1) #"!" #t)
                       (trial "past end" #"!" '(2) #"!" #f))))

;; Run the language's printer, then load its output with the kernel reader.
(define (reload-printed-kernel source)
  (define path (make-temporary-file "printed-kernel~a.rkt"))
  (dynamic-wind
    void
    (λ ()
      (with-output-to-file path #:exists 'truncate
        (λ () (dynamic-require `(submod ,source main) #f)))
      (dynamic-require path 'kernel))
    (λ () (delete-file path))))

(define-runtime-path store-once "../examples/store-once.rkt")
(define-runtime-path store-once-narrow "../examples/store-once-narrow.rkt")
(define-runtime-path store-twice "../examples/store-twice.rkt")

(test-case "assignment to the caller's tmp selects wide addition through a rule"
  (define inputs (words32 2147483647 1))
  (check-machine 'macro-wide (reload-printed-kernel store-once)
                 (list (trial "eight-byte output" (bytes-append inputs (words 42)) '(0 4 8)
                              (bytes-append inputs (words 2147483648)) #t))))

(test-case "changing only the output type selects wrapping addition through the same rule"
  (define inputs (words32 2147483647 1))
  (check-machine 'macro-narrow (reload-printed-kernel store-once-narrow)
                 (list (trial "four-byte output" (bytes-append inputs (words32 42) #"tail") '(0 4 8)
                              (bytes-append inputs (words32 -2147483648) #"tail") #t))))

(test-case "each invocation binds its own tmp and can read the caller's tmp"
  (check-machine 'macro-twice (reload-printed-kernel store-twice)
                 (list (trial "narrow store followed by wide store"
                              (bytes-append (words32 2147483647 1) (words 42)) '(0 4 8)
                              (bytes-append (words32 -2147483648 1) (words -2147483647)) #t))))

(define-runtime-path add-and-store "../examples/add-and-store.rkt")
(define-runtime-path forward-swap "../examples/forward-swap.rkt")
(define-runtime-path call-snapshot "../examples/call-snapshot.rkt")
(define-runtime-path call-condition "../examples/call-condition.rkt")

(test-case "the callee's return signature selects wide addition"
  (check-machine 'direct-add (reload-printed-kernel add-and-store)
                 (for/list ([input (list (words32 2147483647 1) (words32 -2147483648 -1))]
                            [sum '(2147483648 -2147483649)])
                   (trial "signed result" (bytes-append input (words 42) #"!") '(0 4 8)
                          (bytes-append input (words sum) #"!") #t))))

(test-case "forwarded addresses designate the caller's locations"
  (check-machine 'forward (reload-printed-kernel forward-swap) swaps))

(test-case "a later argument overwrites the source of an earlier value argument"
  (check-machine 'snapshot-call (reload-printed-kernel call-snapshot)
                 (list (trial "first sees old x" (words32 3 7 42) '(0 4 8) (words32 7 7 3) #t))))

(test-case "callee status is independent of its Boolean result"
  (define initial (words 3 7 1 11))
  (check-machine 'condition (reload-printed-kernel call-condition)
                 (list (trial "true" initial '(0 8 16) (words 7 1 1 11) #t)
                       (trial "false" initial '(0 8 24) (words 7 3 1 11) #t)
                       (trial "failure after store" initial '(0 8 32) (words 7 7 1 11) #f))))

(test-case "scalar entry arguments and results use caller-provided slots"
  (check-machine 'scalar-entry
                 (lower '((: id (→ Boolean Boolean)) (define (id b) b)))
                 (list (trial "true byte normalized" (bytes 42 17) '(0 1) (bytes 42 1) #t)
                       (trial "false result" (bytes 0 17) '(0 1) (bytes 0 0) #t)
                       (trial "result slot out of bounds" (bytes 42) '(0 1) (bytes 42) #f))))

(test-case "failure in a forwarded Void call skips the caller's remaining store"
  (define program
    (lower '((: forward! (→ (Mutable-Box Int64) (Mutable-Box Int64) (Mutable-Box Int64) Void))
             (define (forward! &dst &src &probe)
               (define saved dst)
               (copy-two! &dst &src &probe)
               (set! src saved))
             (: copy-two! (→ (Mutable-Box Int64) (Mutable-Box Int64) (Mutable-Box Int64) Void))
             (define (copy-two! &dst &src &probe)
               (set! dst src)
               (set! dst probe))
             (: entry! (→ (Mutable-Box Int64) (Mutable-Box Int64) (Mutable-Box Int64) Void))
             (define (entry! &a &b &c) (forward! &a &b &c)))))
  (check-machine 'void-forward program
                 (list (trial "late read" (words 3 7) '(0 8 16) (words 7 7) #f))))
