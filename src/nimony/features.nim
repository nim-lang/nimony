#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.


type
  Feature* = enum ## A feature is a language mode that is purely frontend-related.
                  ## A `CheckMode` is something Hexer needs to know about too.
    InvalidFeature
    UntypedFeature
    CanRaiseFeature
    LenientConvertersFeature
    AutoClosuresFeature
    LenientNilsFeature
    IgnoreStyleFeature
      ## Nim-2-style "style insensitivity": identifier lookup ignores
      ## underscores and ASCII case after the first character. Strictly a
      ## sem-frontend toggle; hexer / lengc / nifmake are unaffected.
    VarToverloadsFeature
      ## Nim-2-style overloading by `var T`: when two routines differ only
      ## in whether a parameter is `var T` or `T`, prefer the `var T`
      ## overload (mirrors `sumGeneric` +1 for `tyVar` in old Nim's
      ## `complexDisambiguation`).
    LenientFloatsFeature
      ## Nim-2-style implicit narrowing of float *values* (named constants and
      ## arbitrary expressions, not just literals) to a smaller float type,
      ## e.g. passing a `float64` constant where a `float32` is expected. Off by
      ## default because the narrowing can silently lose precision; opt in with
      ## `.feature: "lenientFloats".` (v2 implies it).
    LenientAliasingFeature
    RuntimeContractsFeature
      ## Check `.requires` contracts at run time only: the `if not cond: panic`
      ## guard hexer emits into the callee becomes the sole check, and no call
      ## site in this module is judged statically. The opt-out for code the
      ## prover gets *wrong* — or that simply wants no compile-time diagnostics
      ## about contracts at all.
    StaticContractsFeature
      ## Every `.requires` a call site in this module carries must be *proven*,
      ## not merely not-disproven. This is where contracts are headed. It is not
      ## the default yet for one measured reason: the prover cannot track a
      ## container's length through its construction, so `var s = newSeq[int](4)`
      ## followed by `s[0]` is undecided and demanding proof everywhere still
      ## rejects a seventh of the test suite. Loops are no longer the obstacle.
      ## `runtimeContracts` wins over it if both are given.
    ExternalProofsFeature
      ## An `ensures`, `{.invariant.}` or `{.assert.}` the prover leaves
      ## undecided is no error: it is an obligation for an external verifier,
      ## which reads the Shoggoth IR and proves every contract itself. A
      ## *disproven* one is still an error.
    AnonBlockBreaksFeature
      ## Nim-2-style `break`: without a label it leaves the innermost loop *or*
      ## `block`. Without the feature an unlabeled `break` only ever leaves a
      ## loop; a `block` is left via `break <blockname>` (RFC #576), which is
      ## what makes a `block` usable as a plain scope inside a loop.
    StaticOverloadsFeature
      ## Nim-2-style preference for `static` parameters: when two candidates
      ## differ only in whether a parameter is `x: static[T]` or `x: T`, prefer
      ## the one taking more constant arguments. Applied as the very last
      ## tiebreaker; without it such candidates are ambiguous.
    AssumeSyncFeature
      ## Turn off the shared-global check for the whole module, as if every
      ## routine body sat in `{.cast(assumeSync).}:`. Without it a mutable
      ## global may only be passed to a `var`/`ptr` parameter of a `.sync`
      ## routine (an atomic operation, `acquire` and the like).
    OwnedRefsFeature
      ## RFC #575: object constructors yield `owned`, so that the creator of
      ## a cell is its owner. `owned ref T` / `owned proc` themselves are
      ## always a statically checked unique ownership annotation; this only
      ## opts a module into the discipline for values it never wrote `owned`
      ## for.
    TotalWhensFeature
      ## A `when` whose conditions test platform names (`defined(linux)`,
      ## `defined(windows)`, `defined(amd64)`, ...) is not resolved here but
      ## becomes an `if` over `(defined "a" "b")`, an opaque `bool` that only
      ## the backend folds, from its `--os`/`--cpu`/`--plat` facts; every
      ## branch is checked, like `if`. Picky: only `defined(a) or defined(b) ...`
      ## conditions over platform names, and only inside routine bodies.
    ImplicitGenericsFeature
      ## Nim-2-style implicit generics: a type class as a parameter type,
      ## `proc f(x: SomeInteger)`, declares a generic parameter, as if written
      ## `proc f[T: SomeInteger](x: T)`, also under `var`/`out`/`sink`. A named
      ## type class (`SomeInteger`, `system.SomeInteger`, a concept) binds once:
      ## the parameters naming it share one type. Any other (`int or float`,
      ## `object`, one a template expands to) gets one per parameter. Not
      ## covered: a type class inside another type (`seq[SomeInteger]`), as the
      ## return type, a bare generic type (`seq`), `typedesc`, `distinct`,
      ## `using`, or in a proc literal or proc type. Without the feature these
      ## are errors (v2 implies it).
    LegacyBorrowsFeature
      ## Nimony 6.0.0's `for` loops: an argument of an inline iterator stands
      ## for the caller's location, which the loop body may change, and only a
      ## `var`/`lent` loop variable borrows. Unsafe: the body can free what the
      ## iterator reads. Without it the arguments are evaluated once, and what
      ## the iterator reads stays borrowed until the loop ends.

func normalizeFeatureName(s: string): string =
  result = newStringOfCap(s.len)
  for ch in s:
    if ch == '_': discard
    elif ch >= 'A' and ch <= 'Z': result.add chr(ord(ch) + (ord('a') - ord('A')))
    else: result.add ch

func parseFeatures*(s: string): set[Feature] =
  case normalizeFeatureName(s)
  # No "resemchoice": re-resolving an `ochoice` against the expansion site is
  # what makes an open symbol open, so it is unconditional now, not a mode.
  of "untyped": {UntypedFeature}
  of "canraise": {CanRaiseFeature}
  of "lenientconverters": {LenientConvertersFeature}
  of "autoclosures": {AutoClosuresFeature}
  of "lenientnils": {LenientNilsFeature}
  of "ignorestyle": {IgnoreStyleFeature}
  of "vartoverloads": {VarToverloadsFeature}
  of "lenientfloats": {LenientFloatsFeature}
  of "lenientaliasing": {LenientAliasingFeature}
  of "runtimecontracts": {RuntimeContractsFeature}
  of "staticcontracts": {StaticContractsFeature}
  of "externalproofs": {ExternalProofsFeature}
  of "anonblockbreaks": {AnonBlockBreaksFeature}
  of "assumesync": {AssumeSyncFeature}
  of "staticoverloads": {StaticOverloadsFeature}
  of "ownedrefs": {OwnedRefsFeature}
  of "totalwhens": {TotalWhensFeature}
  of "implicitgenerics": {ImplicitGenericsFeature}
  of "legacyborrows": {LegacyBorrowsFeature}
  of "v2": {UntypedFeature, LenientConvertersFeature,
            AutoClosuresFeature, LenientNilsFeature, IgnoreStyleFeature,
            VarToverloadsFeature, LenientFloatsFeature, LenientAliasingFeature,
            RuntimeContractsFeature, AnonBlockBreaksFeature, AssumeSyncFeature,
            StaticOverloadsFeature, ImplicitGenericsFeature}
  else: {}
