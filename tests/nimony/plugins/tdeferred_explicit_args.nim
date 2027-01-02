import std/syncio
template Rebind[C, B](c: typedesc[C]; b: typedesc[B]): typedesc {.plugin: "deps/mh_rebind".}
type Box[T] = object
  v: T
proc tag[C, B](x: Rebind(C, B)): int = 1
echo tag[Box[int], string](Box[string](v: "a"))
