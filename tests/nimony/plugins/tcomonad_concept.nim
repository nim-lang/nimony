import std/syncio
template ElemOf[C](c: typedesc[C]): typedesc {.plugin: "deps/mh_rebind".}
type NonEmpty[T] = object
  head: T
  tail: seq[T]
type Comonad = concept
  proc extract(x: Self): ElemOf(Self)
proc extract[T](w: NonEmpty[T]): T = w.head
proc dup[C: Comonad](x: C): ElemOf(C) = extract(x)
echo dup(NonEmpty[int](head: 7, tail: @[]))
