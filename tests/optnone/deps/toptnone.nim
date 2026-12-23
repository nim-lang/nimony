import std/syncio

proc inner(x: int): int = x * 3 + 1
proc outer(x: int): int = inner(x) + inner(x + 1)

echo outer(5)
