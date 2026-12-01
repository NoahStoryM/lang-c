#lang racket/base
(require file/sha1 rackunit racket/file racket/port racket/runtime-path racket/system
         "../c/emit.rkt" "../c/interpreter.rkt"
         (prefix-in hand: "../examples/swap-kernel.rkt")
         (prefix-in surface: "../examples/swap.rkt")
         (prefix-in snapshot: "../examples/snapshot-kernel.rkt")
         (prefix-in max2: "../examples/max2.rkt")
         (prefix-in branch: "../examples/branch-probe.rkt"))

(define-runtime-path driver "driver.c")
(define cc (or (find-executable-path "cc") (raise-user-error 'compiled "cc required on PATH")))
(struct trial (label initial offsets expected success?) #:transparent)
(define (words . ns)
  (apply bytes-append (map (λ (n) (integer->integer-bytes n 8 #t #f)) ns)))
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
