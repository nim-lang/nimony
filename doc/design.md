>      I know a great deal, body guard. I recognise those marks on the back of your hand...
>      A gift from your friend. The one who talks to you in the dark. Talks to you when you
>      visit his shrines. I've visited those shrines, too. But I don't know you, who you are,
>      and who you fight for. You're a mystery, and I can't allow that.
>     -- "Daud"

# Goals

Version 3 will be achieved via a combination of compiler phase rewrites, code reuse, refactorings and porting of compiler code. The primary goal is to finally give us a Nim that offers:

1. Incremental recompilations.
2. No forward declarations for procs and types required.
3. Allow for explicit cyclic module dependencies.
4. Type-checked generics.
5. Avoid the phase ordering problems that plagued Nim for a long time: Destructors and other `=hooks` can be invoked before they have been synthesized successfully which is hard for users to understand.



# Implementation

The implementation uses [NIF](https://github.com/nim-lang/nifspec/blob/master/doc/nif-spec.md) for everything: It is the data format used for communication between the different compiler phases.

The typical compiler pass works on streams of NIF tokens, no tree constructions are required.

Arguably a token stream enforces a principled approach to compiler development where by design subtrees cannot be forgotten to be traversed and handled.

The phases of compilation are:

1. Pure parsing (nifler): Turn Nim code into a dialect of NIF.
2. Semantic checking phase 1 (nimsem): symbol lookups, type checking, template&macro expansions.
3. Semantic checking phase 2 (nimsem): Effect inference. **Not implemented yet.**
4. Inject derefs (and the corresponding mutation checking) (nimsem).
5. Lower control flow to the multi-join form, then prove contracts and eliminate runtime checks on it (nimsem). The result is the module's **Shoggoth IR**.
6. Iterator inlining (shoggoth).
7. Lambda lifting (shoggoth).
8. Inject dups (shoggoth).
9. Lower control flow expressions to control flow statements (eliminate the expr/nkStmtListExpr construct) (shoggoth).
10. Inject destructors (shoggoth).
11. Map builtins like `new` and `+` to "compiler procs" (shoggoth).
12. Translate exception handling (shoggoth).
13. Generate Leng, the **Arkham IR** (shoggoth).
14. Whole-program dead code elimination (shoggoth).
15. Optional: optimize the Leng code, including inlining across modules (shoggoth). Runs only for `--opt:speed` and `--opt:size`.
16. Generate C or LLVM code (lengc), or native code (arkham + nifasm).

These phases have been collected into different tools with dedicated names:
`nifler` parses, `nimsem` does the semantic checking and `nimony` is the
driver that schedules everything (via `nifmake`). `shoggoth` does the lowering
of one module (`shoggoth c`, its passes live in `src/hexer/`), the dead code
elimination (`shoggoth dl`/`shoggoth de`) and the optional optimization
(`shoggoth opt`, its passes live in `src/lengc/shoggoth/`).

## Intermediate representations

The backend has two IRs:

- **Shoggoth IR** is what nimsem publishes for a module, and it is the input of
  shoggoth.
- **Arkham IR** is [Leng](internals/leng-spec.md), which shoggoth produces.
  arkham reads it, and so do lengc and the other back ends.

Both IRs model control flow the same way. This shared model is the
**multi-join IR**: `loop` has a single back-edge, branching is `ite`, and every
other exit is a forward, scoped `jmp` to a `lab`. Many jumps can join at one
label. See [internals/multi_join_ir.md](internals/multi_join_ir.md). In the
code the lowering to this form is still named "Final IR" (`src/finalir/`).

In the Shoggoth IR every nominal type's declaration names its `=hooks` in its
pragmas (`(destroy S)`, `(copy S)`, …). Shoggoth looks hooks up only there.
See [internals/type_hooks.md](internals/type_hooks.md).


## NIF

NIF is a general purpose text format designed for compiler construction. Think of it as a "JSON for compilers". NIF has a short precise specification and a Nim library implementation.

While NIF is almost a classical Lisp, it innovates in these aspects:
1. It uses a separate namespace for tags ("builtins") and source code identifiers. It is most extensible and supports a wide range of abstraction levels. Code that is very high level can be represented effectively as well as code that is close to machine code.
2. Line information is carried around during all phases of compilation for easy debugging and code introspection tools. The line information is based on the difference between a parent and its child node so that the resulting text representation is kept small.
3. Declaration and use of a symbol are clearly distinguished in the syntax allowing for many different tasks to be implemented with a fraction of the usual complexity: "find definition", "find all uses" and "inline this code snippet" are particularly easy to implement.
4. There is an additional format called Nif-index that allows for the lazy on-demand loading of symbols. This is most essential for incremental compilations.


### NIF as foundation for compile-time eval and plugins

NIF is not only the format between compiler phases; it is the foundation for the compile-time evaluation engine and for compiler plugins. Both use the same idea: **compile code to machine code and run it with NIF as input/output**.

- **Compile-time evaluation:** When the compiler needs to run code at compile time (e.g. constant folding, template expansion that runs code), it does not use a separate interpreter. It turns the snippet into NIF (e.g. a `.p.nif`), runs it through the full pipeline (nimsem, shoggoth, lengc, cc, link) to produce a native executable, runs that executable, and consumes the result. So CT eval is “real” compilation and execution; the only special part is that the “program” is a small snippet and its I/O can be NIF or the normal run’s stdout. The same pipeline and the same NIF representation are reused. The executable is built for the target, except when the target OS is not the host's: then it is evaluated for the host OS and CPU, so constant evaluation sees the host's OS (`defined(windows)`, `DirSep`), not the target's. A cross-OS target whose word size differs from the host's (win32, 32-bit ARM, ...) cannot evaluate constants that use `int` yet.

- **Compiler plugins:** Plugins work the same way. A plugin is Nim source marked with `{.plugin.}`. The compiler compiles that source to a standalone executable (with `-d:nimonyPlugin`). When the plugin is invoked, the compiler writes the input to a `.in.nif` file, runs the plugin executable (with paths to the input and optional extra NIF files), and the plugin writes its result to a `.out.nif` file. The compiler then parses that NIF back into the main compilation. So plugins are first-class: they are compiled to native code and communicate purely via NIF. No separate plugin API or interpreter is required.


### CPS and `.passive` procs

Shoggoth performs a continuation-passing style (CPS) transform (see `src/hexer/cps.nim`). This transform is used for both iterators and for **`.passive` procs**: procedures marked with the `{.passive.}` pragma.

A passive proc is one that can “pause” and be resumed later. The CPS pass turns passive procs (and iterators) into state machines that work with a small runtime in `system`: `Continuation` (a function pointer plus an environment), `delay` (which defers execution of a passive call and returns a continuation), and `advance` / a configurable scheduler to step through continuations.

By default, calling a passive proc from normal code **does** run it to completion: execution is driven by a trampoline that repeatedly runs the current continuation until it is done. So from the caller's perspective the call is synchronous. A scheduler can override the trampoline, however, giving fine-grained control over when to run which continuation—enabling runtimes with millions of picothreads (or whatever you call these lightweight cooperative threads). Passive procs can call other passive procs; the CPS transform introduces the necessary continuation state and labels so that control flow, including across call boundaries, is explicit.

This gives a single, unified model for pausable/resumable execution (coroutines, async-like patterns, iterators) that is implemented by a single CPS pass over NIF and a minimal runtime. The implementation is currently not fully documented elsewhere; the main logic lives in shoggoth's CPS pass and in `lib/std/system.nim` (`delay`, `Continuation`, `advance`, `setScheduler`).


## Nifler

The Nifler tool encapsulates the initial Nim-to-NIF translation step and is generally useful for other tools that want to process Nim code without importing the Nim compiler as a library.

Nifler can also evaluate Nim's configuration system, the `nim.cfg` files and the NimScript files so that tools like `nimsuggest` get precise `--path` information and configuration settings without having to import the Nim compiler as a library.

<div style="page-break-after: always;"></div>

## Nimony

The primary point of Nifler is to shield "Nimony" from Nim's compiler internals. Nimony is a new frontend for Nim, designed for:

- Low memory consumption.
- Incremental compilation.
- Tooling. The compiler continues after an error and supports "find all usages" and "goto definition"
  which work much more reliably since generics and macros are type-checked too.
- Efficient handling of code bases that make heavy use of **generics, type computations and macros**.
- Reducing the bug count by orders of magnitute. A "Minimal Redundancy Internal Representation" is used, ensuring that there is only one access path to a piece of data. The internally used data structures cannot get out of sync.


## Shoggoth

Shoggoth's job is to "lower" high level Nim code to low level Nim code that does not use features such as closures, iterators and automatic memory management. It is planned to only support Nim's ARC/ORC scheme of doing memory management. In the old compiler ARC/ORC was very complex to support as the problem was not as well understood as it is now: A key insight here is to split up the tasks into multiple well-defined subtasks:

1. Inject dups/copies: This can produce weird constructs like `while (;let tmp = f(); tmp.value)`.
2. Lower control flow *expressions* to *statements*. This means `if` and `case` do not produce values anymore.
3. Inject destructors: Now that values have been bound to temporaries explicitly and the control flow has been simplified it is rather easy to inject `=destroy(x)` calls at scope exists.

As previously mentioned, shoggoth also does:

- Map builtins to Nim's runtime.
- Iterator inlining.
- Eliminate closures by performing "lambda lifting".
- Translate exception handling constructs to Leng's supported error handling.
- The final Leng code generation.

<div style="page-break-after: always;"></div>

### Leng code generator

The primary task left for the Leng generator is "expansion". It performs backend tasks that need to operate on multiple NIF files at once:

- It copies used imported symbols into the current NIF file. As a fix point operation
  until no foreign symbols are left.
- `importc`'ed symbols are replaced by their `.c` variants.
- `importc`'ed symbols might lead to `(incl "file.h")` injections.
- Nim types must be translated to Leng types.
- Types and procs must be moved to toplevel statements.

