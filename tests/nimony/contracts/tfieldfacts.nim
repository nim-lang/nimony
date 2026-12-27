# The fields of a constructed (`T(f: v)`) or copied (`x = y`) object value are
# locations of their own, so an `.ensures` about `result.f` can be proven: by a
# `result = T(...)`, a `return T(...)`, a local that is returned, a join of two
# such stores, and nested constructors. A copy keeps its fields when its source
# is written afterwards. A copy of a parameter carries its fields over (#3421).

{.feature: "staticContracts".}

import std/syncio

type
  Hit = object
    thing: int
    dist: float64
  Outer = object
    inner: Hit
    n: int

const things = [10, 20, 30]

func probe(thing: int; d: float64): Hit {.requires: thing >= 0 and thing < 3,
    ensures: result.thing >= -1 and result.thing < 3.} =
  if d < 0.0:
    return Hit(thing: -1, dist: 0.0)
  return Hit(thing: thing, dist: d + float64(things[thing]))

func viaLocal(d: float64): Hit {.ensures: result.thing >= -1 and result.thing < 3.} =
  let h = probe(2, d)
  return h

func viaJoin(d: float64): Hit {.ensures: result.thing >= -1 and result.thing < 3.} =
  var best = Hit(thing: -1, dist: 0.0)
  let h = probe(1, d)
  if d < 5.0:
    best = h
  result = best

func copySurvives(x: int): Hit {.ensures: result.thing >= 0 and result.thing < 3.} =
  var a = Hit(thing: 1, dist: 0.0)
  var b = a
  a.thing = x
  result = b

func nested(x: int): Outer {.requires: x >= 0 and x < 3,
    ensures: result.inner.thing >= 0 and result.inner.thing < 3.} =
  let h = Hit(thing: x, dist: 0.0)
  return Outer(inner: h, n: 1)

func copyParam(o: Outer): Outer {.ensures: result.n == o.n and
    result.inner.thing == o.inner.thing.} =
  result = o

func keepsN(o: Outer; x: int): Outer {.ensures: result.n == o.n.} =
  result = o
  result.inner.thing = x

func use(h: Hit): int {.requires: h.thing >= 0 and h.thing < 3.} =
  things[h.thing]

# A plain field beside a `case` shares no storage: the other fields keep their facts.
type
  Tagged = object
    hit: Hit
    n: int
    case flag: bool
    of true: a: int
    of false: b: int

proc storeBesideCase(t: var Tagged): int =
  result = 0
  if t.n >= 0 and t.n < 3:
    t.hit.thing = 7
    result = things[t.n]

proc storeInSink(o: sink Outer): int =    # ... nor does a part of a `sink` parameter
  result = 0
  if o.n >= 0 and o.n < 3:
    o.inner.thing = 7
    result = things[o.n]

# A store to a part of an array element leaves the array's siblings alone, so the
# bound held by the `range` field `n` is still known at the store and after it.
type
  Counted = object
    a: array[4, Hit]
    n: range[0..4]

proc storePart(s: var Counted; i: int) =
  if i >= 0 and i < s.n:
    s.a[i].thing = 1
    inc s.a[i].thing

proc storeInLoop(s: var Counted) =        # ... also on the next iteration
  if s.n > 0:
    for j in 0..1:
      s.a[s.n - 1] = Hit(thing: j)
      s.a[s.n - 1].thing = j + 5

# A `func` writes nothing but what it is handed: in a loop, the other fields of
# the variable keep their facts.
func setTo(x: var int; y: int) = x = y

proc loopFuncArg(t: var Outer): int =
  result = 0
  if t.n >= 0 and t.n < 3:
    for i in 0..1:
      result = result + things[t.n]
      setTo(t.inner.thing, i)

# ... and a `proc` cannot write an owned variable it is not handed.
proc bump(h: var Hit) = inc h.thing

proc loopOwnedSeq(): int =
  var hits = @[Hit(thing: 1), Hit(thing: 2)]
  for i in 0 ..< hits.len: bump(hits[i])
  result = 0
  for h in hits: result = result + h.thing

let h = viaLocal(1.0)
if h.thing != -1:
  echo use(h)
echo viaJoin(1.0).thing, " ", probe(0, -1.0).thing, " ", copySurvives(7).thing,
  " ", nested(2).inner.thing
let o = Outer(inner: Hit(thing: 2, dist: 0.0), n: 4)
echo copyParam(o).n, " ", keepsN(o, 7).n, " ", keepsN(o, 7).inner.thing
var tagged = Tagged(n: 1, flag: true, a: 5)
echo storeBesideCase(tagged), " ", storeInSink(Outer(n: 2))
var counted = Counted(n: 3)
storePart(counted, 2)
storePart(counted, 3)
echo counted.a[2].thing, " ", counted.a[3].thing
storeInLoop(counted)
echo counted.a[2].thing
var looped = Outer(n: 1)
echo loopFuncArg(looped), " ", loopOwnedSeq()
