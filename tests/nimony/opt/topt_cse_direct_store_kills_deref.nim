# A store that names a local directly also changes what a pointer to that
# local reads: CSE must not reuse `pa[]` across `a1 = ...`.

import std/syncio

proc straight(p0: uint64) =
  var a1 = not (p0 + p0)
  let pa = addr a1
  var g = pa[]
  a1 = 0'u64
  g = g + pa[]      # reads the new a1
  echo g, " ", a1

proc inLoop(p0: uint64; n: int) =
  var a1 = p0
  let pa = addr a1
  var g = 0'u64
  var i = 0
  while i < n:
    g = g + pa[]    # not invariant: the loop writes a1
    a1 = a1 + 1'u64
    inc i
  echo g, " ", a1

# Parameters and globals all name the caller's memory, so they may alias.
var g0 = 5

proc twoPtrs(p, q: ptr int): int {.noinline.} =
  let a = q[]
  p[] = 0
  result = a + q[]

proc globalStore(x: var int): int {.noinline.} =
  {.cast(assumeSync).}:
    let a = x
    g0 = 0
    result = a + x

proc globalStoreInLoop(p: ptr int): int {.noinline.} =
  {.cast(assumeSync).}:
    result = 0
    for i in 0..<3:
      result += p[]
      g0 = 1

proc set0(p: ptr int) {.noinline.} = p[] = 0

proc callStore(p, q: ptr int): int {.noinline.} =
  let a = q[]
  set0(p)
  result = a + q[]

straight(5'u64)
inLoop(5'u64, 3)
var x = 5
echo twoPtrs(addr x, addr x)
{.cast(assumeSync).}:
  echo globalStore(g0)
  g0 = 5
  echo globalStoreInLoop(addr g0)
x = 5
echo callStore(addr x, addr x)
