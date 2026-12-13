# A `[]` overload constrained by a concept that itself requires `[]` (#3266).
# Resolving any subscript probes the generic overload, whose constraint asks
# whether the argument satisfies `Container[T]`, whose requirement probes the
# same overload again. The re-entrant question is answered "not satisfied".

import std/syncio

type
  Key = object

  Container[T] = concept
    func `[]`(x: Self, k: Key): T

func `[]`[T: HasDefault; C: Container[T]](x: C, i: BackwardsIndex): T =
  default(T)

type
  Box = object
    v: int

func `[]`(b: Box, k: Key): int = b.v

let a = [1, 2, 3]
echo a[0]           # the generic overload is no candidate: no `[](array, Key)`
let b = Box(v: 7)
echo b[Key()], " ", b[^1]   # `Box` is a `Container[int]`
