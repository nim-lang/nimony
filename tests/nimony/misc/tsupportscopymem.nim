# `supportsCopyMem` used outside the main module (deps/mcopymem.nim).
import std/[syncio, typetraits]
import deps/mcopymem

echo resIsPlain, " ", plainIsPlain(), " ", viaWhen()

type W[T] = object
  w: T
proc generic[T](x: T): bool = canFormCycles(W[T]) or supportsCopyMem(seq[T])
echo generic(1)
