# `T(a)` is an l-value when `a` is one and T is a's type or a distinct of it.
import std/syncio

type
  D = distinct int
  O = object
    f: int

proc main =
  var x = 1
  let p = addr int(x)
  p[] = 5
  var d = D(3)
  let q = addr D(d)
  inc int(d)
  var o = O(f: 1)
  (addr O(o))[].f = 7
  echo x, " ", int(q[]), " ", o.f
main()
