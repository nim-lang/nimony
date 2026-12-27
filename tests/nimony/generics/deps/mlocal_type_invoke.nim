proc xgen*[T](v: T): int =
  type B = object
    t: T
  var s: seq[B] = @[B(t: v), B(t: v)]
  result = s.len

# The private fields of the types a body declares, read and written by that
# body in an instance made from another module.

proc objField*[T](v: T): int =
  type
    O = object
      k: int
    R = object
      x: T
      o: O
  var r = R(x: v, o: O(k: 3))
  inc r.o.k
  result = r.o.k

proc refField*[T](v: T): int =
  type R = ref object
    k: int
    x: T
  var r = R(k: 4, x: v)
  r.k = 5
  result = r.k

proc blockField*[T](v: T): int =
  block:
    type N = object
      k: int
      t: T
    var n = N(k: 6, t: v)
    result = n.k

proc localGenericField*[T](v: T): int =
  type H[U] = object
    u: U
    t: T
  var h = H[int](u: 7, t: v)
  result = h.u

proc inheritedField*[T](v: T): int =
  type
    P = object of RootObj
      k: int
    C = object of P
      t: T
  var c = C(k: 8, t: v)
  result = c.k

proc localProcField*[T](v: T): int =
  type L = object
    k: int
    t: T
  proc get(l: L): int = l.k
  result = get(L(k: 9, t: v))

iterator iterField*[T](v: T): int =
  type I = object
    k: int
    t: T
  var i = I(k: 10, t: v)
  yield i.k

template tmplField*(v: int): int =
  type TL = object
    k: int
  var tl = TL(k: v)
  tl.k

# Reads `k` of whatever it is given, judged in this module: a type another
# module's generic declares keeps its private field private.
proc touchK*[U](u: U) {.untyped.} = discard u.k

proc elemField*[T](v: T): int =
  type B = object
    k: int
    t: T
  var s: seq[B] = @[B(k: 12, t: v)]
  s[0].k = 13
  result = s[0].k

proc noTypevarField*[T](v: T): int =
  type B = object
    k: int
  result = 0
  for x in @[B(k: 6), B(k: 8)]: inc result, x.k
