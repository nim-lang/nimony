import std/syncio

type A* = ref object of RootObj

method plain*(a: A; xs: varargs[int]) {.base.} = echo "A.plain ", xs.len
method middle*(a: A; xs: varargs[string]; k: int) {.base.} = echo "A.middle ", xs.len
