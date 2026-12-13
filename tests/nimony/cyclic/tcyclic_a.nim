import std/syncio
import mcyclic_b {.cyclic.}

type A* = object

func fromA*(): int = 1

func useB*(b: B): int = fromB()

echo fromA()
echo useB(B())
