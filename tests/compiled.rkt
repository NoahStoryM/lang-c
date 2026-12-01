#lang racket/base
(require file/sha1 rackunit racket/file racket/port racket/runtime-path racket/system
         "../c/emit.rkt" "../c/interpreter.rkt"
         (prefix-in hand: "../examples/swap-kernel.rkt")
         (prefix-in surface: "../examples/swap.rkt")
         (prefix-in snapshot: "../examples/snapshot-kernel.rkt"))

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
        (check-exn exn:fail:contract? (λ () (apply interpret! kernel memory offsets))))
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
(test-case "empty read at the end of the region"
  (check-machine 'empty '(define (f p) (memory-set! p (memory-ref p 0)))
                 (list (trial "at end" #"!" '(1) #"!" #t)
                       (trial "past end" #"!" '(2) #"!" #f))))
