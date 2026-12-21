# The Lean backend

`leanback` proves a module's contracts with [Lean 4](https://lean-lang.org).
It is a custom backend of stage `"shoggoth"` (see the `build` pragma in
[language.md](language.md#build-pragma)): it reads the module's Shoggoth IR,
where `requires`, `ensures`, loop invariants, assertions and custom pragmas are
still present, and writes one Lean theorem per verification condition (VC).
Lean proves them while the program is compiled, and a VC that Lean cannot
prove fails the build and names the Nim line it belongs to.

```nim
import std/leanspec
{.feature: "externalProofs".}
verifyWithLean()

proc isort(s: var seq[int]) {.ensures: sortedRange(s, 0, s.len) and perm(s, old(s)).} =
  ...
```

`src/leanback/examples/isort.nim` is a complete example: insertion sort,
proven to sort and to permute its input. `isort_swap.nim` is the same with the
swap in a helper routine.

Lean must be installed: `lean` on the `PATH`, in `~/.elan/bin`, or named by
`$LEAN`. The generated file is `<module>.s.nif.leanback.out.nif.lean` in the
nimcache; Lean's output for a failed run is next to it, with `.log` appended.

## What is proven

For every routine of the module with a body (generic ones and spec functions
aside):

- the precondition of every call, which includes every `seq` index;
- that no integer operation of the program overflows its type;
- every loop invariant, on entry and at every `continue`;
- every `{.assert.}`;
- the routine's `ensures`, at every `return` and at the end of the body.

A routine's own `requires` is assumed.

A call is verified modularly: only the callee's contract counts, never its
body. Its precondition is a VC. Every argument passed to a `var` parameter
gets a fresh value, and so does the result, and the callee's `ensures` is
assumed of them, with `old(p)` meaning the argument before the call. So a
callee's `ensures` has to state everything its callers rely on. Recursion
needs nothing special, but what is proven is *partial* correctness: nothing
shows that a loop or a recursion ends.

## The spec module, `std/leanspec`

- `verifyWithLean()` routes the module through the backend.
- `old(x)`, in an `ensures` or an invariant: the value `x` had on entry.
- Spec functions: `sortedRange(s, lo, hi)`, `leRanges(s, lo1, hi1, lo2, hi2)`,
  `perm(a, b)` and `swapped(s, i, j)`. Each one has a Nim body, so it can also be called at run
  time, but the prover only sees the Lean definition its `lean` pragma names.
  A spec function of your own is a `func` with `{.lean: "Name".}`, and a Lean
  definition `Name` has to exist.

`{.feature: "externalProofs".}` keeps nimsem from rejecting what its own
prover cannot decide: an `ensures`, invariant or assertion it leaves undecided
becomes an obligation for the backend. A disproven one is still an error.

## How

The VCs come from forward symbolic execution of the multi-join IR. A loop is a
cut point: its invariants are proven on entry, the locals the body writes get
fresh values, the invariants are assumed, and the body runs once. A call is
replaced by its contract. Nimony's aliasing rules make this sound without a
memory model: a `var seq[int]` parameter is a value inside the body.

Integers are Lean `Int`, and every operation of the program has a VC that its
result fits its type, so the unbounded model agrees with the wrapping one.
Arithmetic in a contract is plain math, because a contract never runs.

The Lean side is `src/leanback/Nimony.lean`, copied in front of every
generated file. A `seq[int]` is a `Nimony.Seq`, used only through
`get`/`set`/`len`. Each VC is closed by the `nimony_vc` tactic. It splits the
goal and unfolds the spec predicates in the goal only, then calls `grind`.
Hypotheses stay folded, and `grind` uses them through `elim` lemmas with
explicit triggers: given an unfolded local `∀`, it picks no useful trigger.

## Limits

The supported fragment is small on purpose: `int` and `bool` locals,
`seq[int]` with `len`, `[]`, `[]=` and `==`, element views,
`if`/`while`/`return`, and calls to routines over these types. A contract
may call spec functions only. Anything else is an error, never silently
skipped. In particular there are no generics, objects, `ref`/`ptr`, globals,
exceptions or routine values. The elements of a
`seq` are not yet known to fit an `int`, so arithmetic on them cannot be
proven not to overflow.
