# Reading a field must work even when the constructor has no address (#3597).
import std/syncio

type Box = object
  n: int

proc read(n: int): int = Box(n: n).n

echo read(7)
