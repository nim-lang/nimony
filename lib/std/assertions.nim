import std/syncio

const assertionsEnabled* = not defined(danger) and not defined(noAssertions)
  ## Whether `assert` expands to anything at all. Follows Nim's convention:
  ## `-d:release` keeps assertions, `-d:danger` removes them, and
  ## `-d:noAssertions` removes them on its own — the last one so a build can drop
  ## the checks without also turning off bound checks and overflow checks, which
  ## is what you want when profiling: an `assert` costs a compare, a branch and a
  ## string literal at every call site, and those are not what is being measured.

func raiseAssert*(msg: string) {.noreturn.} =
  ## Terminates the program after printing an assertion failure. The process
  ## does not return, so the output cannot be observed as a side effect of the
  ## caller.
  {.cast(noSideEffect).}:
    echo "[Assertion Failure] ", msg
    quit 1

func failedAssertImpl*(msg: string) {.noinline, noreturn.} =
  ## Raises an assertion failure, but is hidden from the effect system: the
  ## process terminates, so a failed assertion cannot return a side effect to
  ## its caller. Mirrors upstream Nim's `failedAssertImpl`, and keeps `assert`
  ## usable inside `func` (and therefore inside read-only accessors).
  raiseAssert(msg)

template assert*(cond: bool; msg = "") =
  when assertionsEnabled:
    # The failure path is a single `noreturn` call, never inlined code. Expanding
    # `echo`+`quit` at every site added ~30 instructions of cold code to procs
    # whose hot body is two — which bloats the image, wrecks I-cache density and
    # (worse) pushes tiny accessors like `nifcore.kind` over the inliner's size
    # cap, so they stay real calls forever.
    if not cond:
      failedAssertImpl(msg)
  else:
    # Compiled out entirely. `assert` is a run-time debugging aid and nothing
    # more: a claim the contract prover may rely on is `{.assert: cond.}`, which
    # is judged at compile time and cannot be switched off.
    discard

template doAssert*(cond: bool; msg = "") =
  ## Like `assert`, but always checked: neither `-d:danger` nor
  ## `-d:noAssertions` removes it.
  runnableExamples:
    doAssert 1 + 1 == 2, "math"

  if not cond:
    failedAssertImpl(msg)

template rcOf[T](r: ref T): int =
  ## The zero-based count in the header word at offset 0. A runtime that keeps
  ## flags in its low bits (Nim's `orc`) says how many with `nimRcShift`.
  when declared(nimRcShift): cast[ptr int](r)[] shr nimRcShift
  else: cast[ptr int](r)[]

template assertRc*[T](r: ref T; expected: int; tag: string = "") =
  ## Diagnostic for ref-count tracking. `r` is a `ref T`, internally a
  ## pointer to `{rc: int, d: T}` (see `arc.nim`); reads the rc field at
  ## offset 0 and aborts when it differs from `expected`. `arcDec` returns
  ## true when rc goes negative, so a fresh ref has rc=0 (= 1 logical
  ## reference); each `=dup` adds +1, each `=destroy` adds -1. Use
  ## `assertRc(myRef, 0)` after construction or `assertRc(myRef, n)` after
  ## n duplications to catch over- or under-counting before the symptom
  ## (UAF, double-free, leak) drifts far from the cause.
  let actualRc = rcOf(r)
  if actualRc != expected:
    echo "[assertRc] ", tag, " rc=", actualRc, " expected=", expected,
         " ptr=", cast[int](r)
    quit 1

template assertRcAlive*[T](r: ref T; tag: string = "") =
  ## Looser assertRc: only fail when rc has already gone negative (i.e. the
  ## block has been freed and we're walking dangling memory). Useful when
  ## the exact rc varies with =dup/=destroy interleaving but you still want
  ## to catch use-after-free quickly. Also rejects bogus pointers (large
  ## absolute rc) since arcDec'd-into-positive-billions still indicates the
  ## block was reused for an unrelated allocation.
  if r != nil:
    let actualRc = rcOf(r)
    # Plausible rc values are in [-1, ~10000]. Anything else is corruption.
    if actualRc < -1 or actualRc > 10_000:
      echo "[assertRcAlive] ", tag, " rc=", actualRc, " (corrupt)",
           " ptr=", cast[int](r)
      quit 1
