{.pragma: customPragma, noinit, discardable, tags: [].}

func foo(): int {.customPragma.} = discard

foo()

# A user pragma on a module-level type: those are checked in the first sem
# phase, which must have seen the `{.pragma.}` line.
{.pragma: tp, bycopy.}

type O {.tp.} = object
  a: int

discard O(a: 1)
