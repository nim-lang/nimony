import std/syncio
template Rebind[C, B](c: typedesc[C]; b: typedesc[B]): typedesc {.plugin: "deps/mh_rebind".}
template ElemOf[C](c: typedesc[C]): typedesc {.plugin: "deps/mh_rebind".}
type Box[T] = object
  v: T
type
  Functor = concept
    proc mapImpl[B](x: Self; f: proc (a: ElemOf(Self)): B {.closure.}): Rebind(Self, B)
proc mapImpl[A, B](x: Box[A]; f: proc (a: A): B {.closure.}): Box[B] = Box[B](v: f(x.v))
proc fmap[C: Functor, B](x: C; f: proc (a: ElemOf(C)): B {.closure.}): Rebind(C, B) =
  mapImpl(x, f)
proc s(a: int): string = $a
echo fmap(Box[int](v: 3), s).v
