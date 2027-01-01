# issue #3655: the body of a template declaration is not code. No pass may ask
# for the hooks of the `untyped` locals in it.
import std/assertions

proc forLoop(groups: seq[seq[int]]): int =
  result = 0
  for g in groups:
    template phi(get: untyped): int =
      let t0 = block:
        let q {.inject.} = g[0]
        get
      t0
    result += g.len

proc whileLoop(): int =
  result = 0
  var i = 0
  while i < 2:
    template psi(get: untyped): int =
      let t0 = block:
        let q {.inject.} = i + 1
        get
      t0
    result += psi(q)
    inc i

proc noHooks(): int {.nodestroy.} =
  result = 1
  template chi(get: untyped): int =
    let t0 = block:
      let q {.inject.} = 4
      get
    t0
  result += chi(q)

assert forLoop(@[@[1, 2]]) == 2
assert whileLoop() == 3
assert noHooks() == 5
