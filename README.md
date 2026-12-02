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

## Run the experiment

From the repository root, with Racket and a C11 compiler named `cc` on
`PATH`, add this checkout to Racket's collection search path for the shell:

```sh
export PLTCOLLECTS="$PWD:"
raco test tests/
```

[The surface module](examples/swap.rkt) contains the first example verbatim.
Running either language module prints its kernel as a loadable module.
The following commands go through that printed file on the way to C:

```sh
work=$(mktemp -d)
racket examples/swap-kernel.rkt > "$work/hand.rkt"
racket examples/swap.rkt > "$work/lowered.rkt"
diff -u "$work/hand.rkt" "$work/lowered.rkt"
cat "$work/lowered.rkt"
racket -l c/emit -- "$work/lowered.rkt" > "$work/swap.c"
cat "$work/swap.c"
cc -std=c11 -O2 -Wall -Wextra -Werror -pedantic "$work/swap.c" tests/driver.c -o "$work/swap"
printf '\003\0\0\0\0\0\0\0\007\0\0\0\0\0\0\0' | "$work/swap" 0 8 | od -An -tu1
printf '\003\0\0\0\0\0\0\0' | "$work/swap" 0 0 | od -An -tu1
```

The first image contains the little-endian words 7 and 3. The second contains
the single word 3. Both readers also export the same kernel datum as `kernel`.
A Racket caller can run it with its own mutable byte string:

```racket
(require c/interpreter (prefix-in s: "examples/swap.rkt"))
(define region (bytes-copy #"abcdefghABCDEFGH"))
(interpret! s:kernel region 0 8)
region ; => #"ABCDEFGHabcdefgh"
```

## Trace the two assignments

The two `(Mutable-Box Int64)` annotations determine the eight-byte read
widths. The caller supplies byte offsets for `&a` and `&b`. The kernel
parameters `a` and `b` hold those offsets for the duration of the call.

| Surface form | Kernel operation | Generated C effect |
| --- | --- | --- |
| `(define tmp a)` | Bind `tmp` to `(memory-ref a 8)` | Copy eight bytes from `memory + p0` into local array `v0`. |
| `(set! a b)` | `(memory-set! a (memory-ref b 8))` | Copy the bytes at `p1` into `v1`, then copy `v1` to `memory + p0`. |
| `(set! b tmp)` | `(memory-set! b tmp)` | Copy the saved `v0` to `memory + p1`. |

The interpreter similarly copies the bytes when it evaluates each read.
Even if the two offsets coincide, both stores address the caller's region
and neither touches the saved value. The separate [snapshot probe](examples/snapshot-kernel.rkt)
makes that property observable. It saves three bytes, overwrites their
source, then writes the saved value to a third location:

```sh
racket -l c/emit -- examples/snapshot-kernel.rkt > "$work/probe.c"
cc -std=c11 -O2 "$work/probe.c" tests/driver.c -o "$work/probe"
printf 'oldNEW...!' | "$work/probe" 0 3 6
# NEWNEWold!
```

## Trace an overloaded addition

[The wide example](examples/add-wide.rkt) binds `tmp` to `(+ x y)` and
writes it to an `Int64` location. That use determines the result type at the
binding. [The narrow example](examples/add-narrow.rkt) writes its result to
an `Int32` location. An explicit `(ann (+ x y) Int64)` can select the wide
result even for an unused binding. Conflicting uses are errors, and a call
whose result width is undetermined reports both candidate signatures.

Print the two kernel modules with `racket examples/add-wide.rkt` and
`racket examples/add-narrow.rkt`. Both operations consume two four-byte
little-endian snapshots. `s32le-add-wrap` keeps the low 32 bits in four
bytes, and `s32le-add-wide` sign-extends the inputs and writes their exact
sum in eight bytes. A local still evaluates at its binding, so a later write
to either input leaves the saved sum intact.

## Define a surface rule

A module can define its own surface forms with `define-syntax` and
`syntax-rules`. [The wide example](examples/store-once.rkt) defines `store-once!`
and calls `(store-once! tmp (+ x y))`. The rule binds its own `tmp` to the
sum and writes that value to the caller's `tmp`. Run
`racket examples/store-once.rkt` to see `(memory-set! tmp tmp.1)`.
The destination has type `Int64`, so the addition saved in `tmp.1` is wide.
[The narrow example](examples/store-once-narrow.rkt) changes only the
destination type to `Int32`.

[The two-call example](examples/store-twice.rkt) prints two local bindings,
`tmp.1` and `tmp.2`. Its second addition reads `(memory-ref tmp 4)` from
the caller's location and reads the `x` written by the first invocation.
Each local receives the width required by its own assignment.

## Call another procedure

[The addition module](examples/add-and-store.rkt) defines `add-wide` with
two `Int32` value parameters and an `Int64` result. Its final expression
`(+ x y)` therefore selects wide addition. The second procedure reads its
caller locations, passes the two snapshots to `add-wide`, and writes the
returned eight bytes to its output location. Print the module with
`racket examples/add-and-store.rkt`.

Procedure names are distinct from rule names and the built-in forms
`define`, `begin`, `set!`, `if`, `ann`, `+` and `<`.
An identifier such as `&saved` can name a local snapshot. A reference
first looks up that whole identifier in its lexical scope. When it has
no value binding, the prefix on `&p` requests the caller location `p`.

Each signature precedes its definition. All signatures are available when
checking procedure bodies, including forward calls. A value parameter takes
an `Int32`, `Int64` or `Boolean`. A location parameter takes an explicit
`&p` argument of the same box type. Calls evaluate operands from left to
right. A scalar procedure returns its final expression (or the result of
the selected final branch). A statement call requires a `Void` result.
The direct-call graph must be acyclic in this prototype.

The printed `#%procedures` form lists procedures in source order, with
parameter and result representations: `address`, byte widths `4` and `8`,
`boolean`, and the result-only `void`. A `#%call` takes the callee name
and actual arguments. A terminal `#%return` supplies the scalar result.
The final definition is the host entry. A single address-only procedure
returning `Void` still prints in the original short form.

Both `lc_run` and `interpret!` accept a region and byte offsets. At the
entry boundary each offset supplies either a location or the source of a
scalar snapshot. For a scalar result, append one destination offset after
the arguments. The result is stored there upon success. Boolean slots use
one byte (nonzero means true on input, outputs are 0 or 1). A failure,
including a bad result destination, preserves completed stores.
Inside the generated C each procedure returns an integer success flag.
Its caller allocates separate temporary storage for its scalar result.

[The snapshot example](examples/call-snapshot.rkt) saves the first
argument before the second argument changes its source.
[The Boolean example](examples/call-condition.rkt) makes a successful
false comparison and a failed read observable through different final images.

## Prototype machine

- Surface location parameters have type `(Mutable-Box Int32)` or `(Mutable-Box Int64)`. Local definitions bind values
  in sequence. `begin` splices nested forms into the surrounding body, and
  assignments write to parameter locations.
  In [the conditional example](examples/max2.rkt),
  binary `<` accepts two `Int64` values, and its `Boolean` result is the test of
  a statement `if`.
- Kernel address parameters are byte offsets. A procedure body and a single-binding
  `#%let` body are each one statement; `#%begin` sequences statements left to
  right with implicit memory. A `(memory-ref p n)` produces a snapshot, with
  literal counts from 0 to 255. A `memory-set!` writes exactly the byte length
  of its right-hand snapshot.
- In [the handwritten kernel](examples/max2-kernel.rkt), `s64le<?` reads its
  two operands left to right and compares the eight-byte snapshots as signed
  little-endian two's-complement integers. Its Boolean result can be bound
  with `#%let` or used directly by `#%if`. Only the selected statement runs,
  including its memory checks, as exercised by [the branch probe](examples/branch-probe.rkt).
- The host supplies a contiguous region of eight-bit bytes. Offsets may
  coincide, overlap or be unaligned. Loads and stores copy raw bytes. The
  integer interpretation comes from the arithmetic or comparison operation.
- Each emitted translation unit exports
  `int lc_run(unsigned char *memory, size_t size, const size_t *args, size_t count)`.
  The host supplies valid buffers for the declared lengths (a non-null memory
  base even for an empty region). The procedure captures the offsets at entry.
  It returns 1 on success and 0 on wrong arity or a failed bounds check.
  The interpreter raises an exception on failure. Earlier writes remain
  visible. A zero-byte access at the end of the region succeeds.
- The small test driver takes up to three decimal offsets on the command line
  and a binary image of up to 256 bytes on stdin. It writes the entire final
  image to stdout. The tests compare it with the interpreter and the expected
  bytes, including the bytes left after a later store fails.

## Experimental WebAssembly text target

`racket -l c/emit-wat -- file.rkt` prints WAT from a module's checked
`kernel` export. The experiment covers address parameters, 1–4-byte local
snapshots and memory operations, sequential statements, single-binding lets,
and direct calls with four-byte value parameters/results or a void result.
The final procedure must take only addresses and return void. Zero and wider
snapshot widths, Boolean and eight-byte signatures, arithmetic, comparisons
and conditionals produce an emission error, including in unused procedures.

The module exports one fixed 64 KiB page of memory and
`run(logical_size, ...byte_offsets)`. All arguments are unsigned wasm32
values. The host sets the initial bytes before calling. Normal return means
success. An `unreachable` trap reports a logical bounds failure, and the
host can still read the page. Each access checks its entire width against
the logical size before issuing any load or store. A three-byte snapshot
packs a two-byte and a one-byte load into a single i32. Earlier arguments
stay on the Wasm operand stack across subsequent argument calls.

To rerun the four-path comparison from the checkout root on little-endian
Linux, install Racket, a C compiler, Python 3, Node.js and WABT 1.0.36
(in Debian 13, the `wabt` package includes both tools and runtime sources):

```sh
export PLTCOLLECTS="$PWD:${PLTCOLLECTS:-}"
raco test tests/
python3 experiments/wasm/check.py
```

For another WABT installation, set `WASM2C_RUNTIME` to the directory
containing its matching `wasm-rt.h` and `wasm-rt-*-impl.c` files (default
`/usr/src/wasm2c`). The script prints and reloads both kernels, compiles
direct C with C11, runs each binary module in Node/V8, then feeds the same
file to `wasm2c`. Its C adapter uses WABT's trap recovery and checks the
whole physical tail for a sentinel, as does the V8 host. Each path compares
status and the complete logical byte image with fixed expectations. The
WABT/Node toolchain is needed only for this opt-in comparison.
