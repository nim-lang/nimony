# A generic type invoked with a type declared in a generic proc's body is built
# by each instance, which renames the body's type; not once for the definition.
import std/syncio
import deps/mlocal_type_invoke

proc enumSeq[T]() =
  type E = enum ea, eb
  let x = @[ea, eb]
  echo x[1]

proc seqField[T]() =
  type
    B = object
      v: int
    A = object
      kids: seq[B]
  var a = A(kids: @[B(v: 4)])
  echo a.kids[0].v

proc neverInstantiated[T]() =
  # a type without `T` is declared once, at module level, so the `seq[B]`
  # built here names a `B` the backend sees
  type
    B = object
    A = object
      kids: seq[B]

proc seqOfT[T](x: T) =
  type
    B = object
      t: T
    A = object
      kids: seq[B]
  var a = A(kids: @[B(t: x)])
  echo a.kids.len

type Box[T] = object
  v: T

proc boxOfLocal[T](v: T) =
  type
    L = object
      t: T
    R = ref object
      b: Box[L]
  echo sizeof(R(b: Box[L](v: L(t: v))).b.v.t)

proc localGeneric[T](x: T) =
  type H[U] = object
    u: U
    t: T
  echo H[int](u: 5, t: x).u

enumSeq[int]()
seqField[int]()
seqOfT(1)
boxOfLocal(1)
localGeneric(1)

template tmpl(v: int): int =
  type TB = object
    k: int
  var s: seq[TB] = @[TB(k: v)]
  s[0].k

iterator it[T](v: T): int =
  type IB = object
    t: T
  var s: seq[IB] = @[IB(t: v)]
  yield s.len

proc twoLocals[T](v: T): int =
  type
    P = object
      t: T
    Q = object
      ps: seq[P]
      arr: array[2, P]
  var q = Q(ps: @[P(t: v)])
  result = q.ps.len + q.arr.len

proc tupleArg[T](v: T): int =
  type P = object
    t: T
  var s: seq[(P, int)] = @[(P(t: v), 1)]
  result = s[0][1]

proc boxOfRef[T](v: T): T =
  type R = ref object
    t: T
  let b = Box[R](v: R(t: v))
  result = b.v.t

proc nestedBlock[T](v: T): T =
  block:
    type N = object
      t: T
    var s: seq[N] = @[N(t: v)]
    result = s[0].t

proc outer() =
  type O = object
    k: int
  proc inner[T](v: T) =
    var s = @[O(k: 6)]
    echo s[0].k
  inner(1)
  inner("s")

echo boxOfRef(7)
echo boxOfRef("eight")
echo nestedBlock(9)
echo nestedBlock("ten")
outer()
echo tmpl(3), tmpl(4)
for x in it(1): echo x
for x in it("s"): echo x
echo xgen(1), xgen("s")
echo twoLocals(1), twoLocals("s")
echo tupleArg(1), tupleArg("s")

proc sizeofBox[T](x: T) =
  type B = object
    t: T
  # must not be evaluated for the definition's own `B`
  when sizeof(Box[B]) == 8: echo "eight"
  else: echo "other"

proc recursiveRef[T](x: T) =
  type
    B = ref object
      t: T
      kids: seq[B]
    Alias = seq[B]
  var a: Alias = @[B(t: x, kids: @[])]
  a[0].kids.add B(t: x, kids: @[])
  echo a[0].kids.len

sizeofBox(1'i64)
sizeofBox(1'i8)
recursiveRef(1)
recursiveRef("s")

echo objField(1), objField("s")
echo refField(1), refField("s")
echo blockField(1), blockField("s")
echo localGenericField(1), localGenericField("s")
echo inheritedField(1), inheritedField("s")
echo localProcField(1), localProcField("s")
for x in iterField(1): echo x
for x in iterField("s"): echo x
echo tmplField(11)
echo elemField(1), elemField("s")
echo noTypevarField(1), noTypevarField("s")
proc expandsTmpl[T](x: T): int = tmplField(15)
echo expandsTmpl(1)
