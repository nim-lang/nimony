# An alias of `void` can be declared and used where `void` can.
import std/syncio
type
  V = void
  Id[T] = T
proc p(): V = echo "p"
p()
echo V is void, " ", Id[void] is void
