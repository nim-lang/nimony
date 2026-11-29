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

straight(5'u64)
inLoop(5'u64, 3)
