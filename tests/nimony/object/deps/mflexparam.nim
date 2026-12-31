import std/syncio
type
  Flex* = object
    a*, b*, c*, d*: int64
    tail*: UncheckedArray[int64]
  Own* = object
    a*, b*, c*: int64
    s*: string
    tail*: UncheckedArray[int32]
proc `=destroy`*(x: Own) =
  echo "destroy ", x.a, " ", x.tail[0]
  `=destroy`(x.s)
proc `=wasMoved`*(x: var Own) =
  x.a = 0
  `=wasMoved`(x.s)
proc `=copy`*(dest: var Own; src: Own) =
  dest.a = src.a
  dest.s = src.s
  dest.tail[0] = src.tail[0]
proc sum*(x: Flex): int64 = x.a + x.d + x.tail[1]
proc show*(x: Own): string = x.s & " " & $x.tail[0]
