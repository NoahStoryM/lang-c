# `#lang c`

How far can we use Racket to carry a language design from the notation a programmer writes to the memory operations a machine performs?

This repository is an experiment in designing a C-like language in Racket. The proposed surface language, `#lang c`, has explicit ways to name values and storage locations. Its forms elaborate to `#lang c/kernel`, an inspectable core in which syntactic sugar and source types have been removed. Operations on finite, byte-addressed storage still specify how much memory they read or write. C is the target language.

## First example

```racket
#lang c
(: swap (→ (Mutable-Box Int64) (Mutable-Box Int64) Void))
(define (swap &a &b)
  (define tmp a)
  (set! a b)
  (set! b tmp))
```

In this design sketch, `a` and `b` name the caller's locations. The local `tmp` remembers the initial value read from `a`. What happens when the caller passes the same location twice?

The first experiment will compare a handwritten kernel program with the kernel program produced from this example, run them in a reference interpreter, and inspect the C emitted for the same operations.
