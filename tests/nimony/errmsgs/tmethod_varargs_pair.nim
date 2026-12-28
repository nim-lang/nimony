# `varargs[T]` and `openArray[T]` are one type for a method, whatever the
# conversion: two methods that differ only there would share a vtable slot.
type
  C = ref object of RootObj
  Node = object
proc fromStr(x: string): Node = Node()
proc fromInt(x: int): Node = Node()

method m(c: C; xs: varargs[int]) {.base.} = discard
method m(c: C; xs: openArray[int]) {.base.} = discard
method n(c: C; xs: varargs[Node, fromStr]) {.base.} = discard
method n(c: C; xs: varargs[Node, fromInt]) {.base.} = discard
