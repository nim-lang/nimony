# Storing to the discriminator ends the branch that a view points into.

type
  Kind = enum kA, kB, kC
  Base = object of RootObj
    case tag: Kind
    of kA: xs: array[2, int]
    else: other: int
  Derived = object of Base
  V = object
    name: string
    case k: Kind
    of kA: a: array[1, string]
    of kB:
      case inner: bool
      of true: b: array[2, int]
      of false: t: int
    of kC: c: int

proc direct =
  var v = V(k: kA, a: ["abc"])
  let view = toOpenArray(v.a)
  v.k = kC
  if view.len > 0: discard view[0]

proc nested =
  var v = V(k: kB, inner: true, b: [1, 2])
  let view = toOpenArray(v.b)
  v.inner = false
  if view.len > 0: discard view[0]

proc outer =
  var v = V(k: kB, inner: true, b: [1, 2])
  let view = toOpenArray(v.b)
  v.k = kC
  if view.len > 0: discard view[0]

proc inherited =
  var d = Derived(tag: kA, xs: [1, 2])
  let view = toOpenArray(d.xs)
  d.tag = kB
  if view.len > 0: discard view[0]

proc iterated =
  var v = V(k: kA, a: ["abc"])
  for x in v.a:
    v.k = kC
    discard x.len

direct()
nested()
outer()
inherited()
iterated()
