import std/syncio

# A local of `.passive` proc type initialized from a variable, not a routine.

type H = proc (x: int): int {.passive.}

proc add10(x: int): int {.passive.} = x + 10

var g: H = add10

proc fromGlobal() {.passive.} =
  {.cast(assumeSync).}:
    let h = g
  echo h(1)

proc fromParam(p: H) {.passive.} =
  let q = p
  echo q(2)

fromGlobal()
fromParam(add10)
