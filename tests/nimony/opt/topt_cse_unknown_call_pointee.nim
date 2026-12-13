# A call with no summary (through a proc value) can write what any pointer it
# is handed points to, even one only a local holds: CSE must not reuse `q[]`
# across `fp(q)`.

import std/syncio

proc wr(p: ptr int) = p[] = 0

proc mk(): ptr int {.noinline.} =
  result = cast[ptr int](alloc0(sizeof(int)))
  result[] = 5

proc h(fp: proc (p: ptr int) {.nimcall.}): int {.noinline.} =
  let q = mk()
  let a = q[]
  fp(q)
  result = a + q[]

echo h(wr)
