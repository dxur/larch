# lhc — the larch Haskell compiler

## The idea

A program is a pure value that describes what it wants to do, and the only
thing that ever does anything is a small trusted runtime. The language stays
lazy, and the compiler's job is to turn this model back into fast direct code.

**The program.** Every program is a state machine written as a value: either
`Done result`, or `Do prim k`, meaning "perform this primitive, then call `k`
with the result". do-notation and `>>=` build that chain. Evaluating a program
never runs it, so a program can be copied, stored, inspected or run twice.

**The runtime.** A loop that takes a step, performs its primitive against the
real world, feeds the result to the continuation, and repeats. The primitive
table (files, time, approved native wrappers) is closed, and it is the
only way the language touches the outside world.

**The seal is mechanical.** There is no unsafe escape hatch to forbid, because
there is nothing for one to compile to. The backend knows a closed set of
things: lambdas, lets, cases, constructors, literals, the pure builtins of the
core library, and the `Prim` constructors the runtime interprets. A foreign
call, a raw primop or `unsafePerformIO` has no lowering, so it fails to compile
the same way a call to an undefined function does — in your code or in any
dependency. Code that "does effects" is still pure: it returns `Do prim k`.
Since every piece of code the optimizer sees is pure, nothing can hijack the
step-machine compilation either.

**Laziness stays, with a redesigned thunk.** A thunk is a write-once cell that
goes from `Pending(code, captured values)` to `Done(value)` exactly once.

* No blackholing and no duplicate-evaluation protection: evaluating a thunk
  twice gives the same answer, so racing threads are harmless and parallel
  evaluation is safe.
* A pending thunk is plain data, so snapshots and replay work, and the captured
  variables are released the moment it completes.
* Cycles come only from explicit recursive bindings, so the memory manager
  knows where they can exist.

**The compiler does the heavy lifting.** It can reorder, duplicate, delete and
speculate freely; effect order is the structure of the term, so no rewrite can
break it. It inlines the interpreter, resolves known steps, reassociates binds,
and turns continuations into numbered states of a state machine. It removes
most thunks by speculating cheap, total expressions instead of delaying them
(a total Prelude makes far more of them safe). What it can't remove — dynamic
structure — stays an ordinary closure or loop.

**Failure is explicit.** Expected failures are values (`Result`), propagated
with ordinary do-notation in the `Result` monad. Bugs are panics that stop at a
boundary the runtime owns. No implicit exceptions, no async interruption;
runaway loops are stopped by fuel.

**No new syntax.** lhc compiles standard Haskell (GHC2024). Everything above is
expressed with data types, type classes and do-notation.

## Architecture

```
.hs ─► lhc-frontend (Haskell, uses the `ghc` library)
         parse, rename, typecheck, desugar
         ─► .lhcir  (erased Core: lambdas, lets, cases, constructors, literals)
                  ─► lhc (Rust): lower ─► passes ─► codegen
                                   └─► linked with lhc-rt-native (Rust): step loop,
                                       primitive table, panics, memory
```

GHC is used only as a front end: type classes are already dictionary-passing,
types and coercions are erased, do-notation is `>>=`. Everything from Core down
is ours.

### Pipeline (in `compiler/lhc`)

```
.lhcir ─► lhc Core (core.rs)     pure functional IR, globally unique names
       ─► simplify (simplify.rs) generic: inline, beta, case-of-known-constructor,
                                 constant folding, unroll recursion on consumed
                                 known arguments, dead code
       ─► consteval.rs           evaluate closed expressions at compile time
                                 (the interpreter, bounded by fuel) → static data
       ─► fuse.rs                producer/consumer compositions → single loops
       ─► closed.rs              counting loops summing polynomials → formulas
       ─► unroll (unroll.rs)     specialise the runtime loop to the program
       ─► MIR (mir.rs)           states with effects, branches, jumps; pure
                                 parts remain Core expressions
       ─► lift.rs                local recursive functions become globals
       ─► strict.rs              strictness + Int representation per function
       ─► codegen.rs             LLVM IR text + memory operations
                                 ─► clang -O2, linked with lhc-rt-native
```

Native code (`lhc build`): values are pointers to heap objects
(`runtime/common/src/layout.rs`); a thunk is a write-once cell (THUNK → IND, no
blackholing). Every global function has a worker taking strict `Int`s as raw
`i64` and returning `i64` for `Int` results, plus a boxed wrapper for unknown
calls; known calls evaluate strict arguments first instead of allocating
thunks. Functions use `tailcc`, so tail calls never grow the stack. MIR becomes
one function with a basic block per state.

### Memory: decided by the compiler, no collector

There is no garbage collector and no runtime that discovers garbage. The
compiler knows every place a value is used, so it emits the memory operations
itself, the same way it emits the arithmetic:

* Every pointer a function holds is *owned* (one reference) or briefly
  *borrowed* from an owned object. Code generation records each variable
  occurrence (consumed, looked at, bound, branched on); a backward liveness
  pass then decides each site: the last use *moves* the pointer, earlier
  uses `dup` it; a value dead on a path is dropped right after its last
  use, or at the start of each branch where it is dead.
* Evaluating a variable that is dead afterwards *consumes* it (`@evo`): a thunk
  held only there runs and its cell is freed at once, never updated.
* Matching a constructor that dies in the match is a *drop specialization*:
  if this was its last reference the cell goes straight back to the free list
  and its fields are taken over, with no counting at all; otherwise the used
  fields get one more reference.
* Local recursive functions are lambda-lifted (`lift.rs`) into globals, so
  closures never capture themselves. The only cycles left are recursive data
  bindings (`let xs = 1 : xs`), which are never freed; top-level values (CAFs)
  live for the whole run.

* Long lists of characters made at run time (input, file contents, string
  literals, long `show` results) are *packed*: a `PACK` object is a position
  in a contiguous `BLOB` of elements (one byte each for Latin-1 text, four
  otherwise) in front of an ordinary list. ASCII input keeps the buffer it
  was read into, and literals point at their static bytes. Generated code
  never looks inside a pack; to `@ev`/`@evo` it is lazy, like a thunk.
  Consumed through its only reference, a pack advances in place and becomes
  the tail of the new cell (inline in the generated code), so a list walked
  once costs one recycled cell at a time, whatever its length. Forced while
  shared, it unpacks its next 32 elements into cells followed by a pack over
  the same blob: about what a plain list costs. `putStr` of a pack copies
  the run out directly. Strings under 32 characters stay plain cells, since
  walking a pack costs a cell per element anyway. Lists built by
  accumulation become `ARRAY` buffers at compile time (`buffers.rs`).

What remains at run time is a 32-bit count in each header (0 = static, never
counted) for values that really are shared, and per-size free lists that the
inline allocator takes from before bumping. `LHC_CHECK_RC=1 lhc build ...`
builds a checking variant: freed objects are poisoned instead of reused, every
reference operation checks for poison, and the number of objects still live at
exit is printed. `tests/examples.sh` runs every example this way too.

The unroller is an online partial evaluator of the runtime loop
`loop { (p, f') = f(a); a = effect(p) }` and knows nothing about `>>=`, monads
or the library. A *configuration* is the program expression about to be
stepped. Driving reduces its head generically (unfold calls, case-of-case,
float lets, propagate committed definitions); `Done` becomes `return`,
`Do p k` becomes `r <- p` followed by `k r`, and a case on a run-time value
becomes a branch. A configuration equal to an earlier one up to free variables
becomes a jump. Arguments stay static unless an ancestor on the current path
has the same shape and the configuration did not shrink; then they are
generalised into parameters so the loop folds (`countdown 3, 2, 1, ...` folds;
comparing against the literal `"quit"` unrolls exactly 4 levels). Two limits
keep specialisation finite when a loop walks run-time data (an interpreter
over a program tree):

* what a branch learns about a run-time value (`p = Br l i o r`) is
  substituted into the rest of the path only while known structure nests at
  most 2 deep; past that, only where the value is scrutinised again;
* each *skeleton* (a configuration with all its calls' arguments abstracted)
  gets 16 specialised states; after that every argument, constructors
  included, becomes a parameter and the call folds into one generic state.

Past the whistle's limits a step is left `residual`, run by the dynamic loop.

`lhc mir FILE.hs` prints the result; `tests/examples.sh` checks that every
example behaves identically at `-O0` (plain interpreter), `-O1` (simplifier)
and `-O2` (unrolled MIR).

### The core library (`libs/core`)

Modelled on Rust's `core`: ordinary source whose items the compiler treats
specially ("lang items"), found by qualified name.

* `Lhc.Core` — `Int`, `IO` (the program type: `Done` / `Do`, not GHC's `IO`), `Prim`, and the pure builtins (`addInt`, ...).
  A builtin is declared with a type and a placeholder body; the backend supplies
  its meaning. `Prim` constructors are the runtime's primitive table.
* `Prelude` — classes and functions written in plain Haskell on top of
  `Lhc.Core`. Imported implicitly; GHC's `base` is not visible at all.

User code is compiled with `RebindableSyntax` + `ImplicitPrelude`, so literals,
`if` and do-notation resolve to the core library rather than to `base`.
Only `ghc-prim` (wired-in `Char`, `Bool`, lists, tuples) and `ghc-bignum`
(the `Integer` type of literals) are exposed; nothing from them lowers except
the handful of wired-in constructors and string-literal helpers.

### Layout

```
cli/              larch (package manager, Haskell)
compiler/
  frontend/       lhc-frontend (larch package, depends on `ghc`)
  lhc/            Rust: IR, lowering, interpreter, later passes + codegen
runtime/
  common/         lhc-rt-common (Rust): step loop, primitive table, object layout
  native/         lhc-rt-native (Rust staticlib): linked into every compiled program
libs/core/        the core library (src/Lhc/Core.hs, src/Prelude.hs)
examples/, bench/ lhc packages (one binary per file in src/bin/)
```

### Files

Files and the standard streams are primitives in the closed table
(`Lhc.Core.Prim`); the Prelude builds the familiar functions on top in plain
Haskell (`putStr` is `Write stdout`, `readFile` opens, reads and closes a
handle).

* Files and the standard streams are handles (0, 1, 2 are stdin, stdout,
  stderr). Expected failures — a missing file, the end of input — come back
  as `Err` values (`Result` is a monad, so `do` stops at the first `Err`).
* There are no threads for now: the program is one step loop on one heap.
  Real multithreading is a later design.

### lhc packages in larch

A package with `compiler = "lhc"` in `[package]` uses the usual layout
(`src/Main.hs`, `src/bin/*.hs`) and is built by lhc: `larch build`, `run`
(`--release`) and `check` work; `test`, `doc` and `repl` skip it for now, and
it cannot have dependencies yet. larch finds lhc through `$LHC`, an enclosing
Cargo workspace's `target/{release,debug}/lhc` (when developing lhc), or the
PATH.

`larch-analyzer` gives HLS lhc's language: larch asks `lhc ide-flags`, which
prints the front end's own GHC flags (core library on the search path, `base`
hidden, rebindable syntax, ...), so the editor typechecks exactly what lhc
compiles. Every lhc package of a workspace, and the core library itself, gets
the same flags (all their module directories, the core modules as targets):
HLS makes one unit per set of flags and a file belongs to one unit only, so
separate flags would leave the core modules to whichever package was opened
first.

## Milestones

* **M0** — frontend dumps Core; Rust lowers it and interprets `main` lazily
  through the runtime's step loop.
* **M1** — a real Prelude: total functions, `Result`, `Eq`/`Ord`/`Show`/`Num`/
  `Monad`, deriving, files and time primitives.
* **M2** — native code via Cranelift.
* **M3** — compile-time memory management (done: see above), fuel.
* **M4** — the optimizer: interpreter inlining, step machines, thunk speculation.

## IR format (`.lhcir`, M0)

S-expressions. Strings are `"..."` with `\\`, `\"` and `\xNN` (byte) escapes.

```
(module "Name" decl*)
decl  := (bind "name" expr)
expr  := (var "name")                       local or global
       | (con "name" tag arity)             data constructor
       | (lit int "123") | (lit char 97) | (lit str "bytes") | (lit double "1.5")
       | (app expr expr+)
       | (lam ("x" ...) expr)
       | (let "x" expr expr)
       | (letrec (("x" expr) ...) expr)
       | (case expr "binder" alt*)
alt   := (alt (con "name" tag arity) ("x" ...) expr)
       | (alt (lit ...) () expr)
       | (alt default () expr)
```
