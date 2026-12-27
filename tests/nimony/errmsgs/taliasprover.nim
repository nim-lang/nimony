# The prover keeps a fact about a variable only while nothing can write it
# without naming it (doc/language.md, "Aliasing"). Each routine below loses
# the fact `x < 10` its guard established, so in a `staticContracts` module
# the index is an error.

{.feature: "staticContracts".}
{.feature: "assumeSync".}

type
  Obj = object
    n: int
  Big = object
    n: int
    pad: array[16, int]

var g = 3
var arr: array[10, int]
proc clobber() = g = 1000000000

proc r3addr(a: int): int =          # R3: an address taken anywhere in the routine
  var x = a
  let p = addr x
  result = 0
  if x >= 0 and x < 10:
    p[] = 1000000000
    result = arr[x]

proc r4capture(a: int): int =       # R4: a closure names the local
  var x = a
  proc bump() {.closure.} = x = 1000000000
  result = 0
  if x >= 0 and x < 10:
    bump()
    result = arr[x]

proc r7proc(v: var Obj): int =      # R7: a `proc` call
  result = 0
  if v.n >= 0 and v.n < 10:
    clobber()
    result = arr[v.n]

proc r7ref(v: var Obj; r: ref Obj): int =   # R7: a write through a `ref`
  result = 0
  if v.n >= 0 and v.n < 10:
    r.n = 1000000000
    result = arr[v.n]

proc r7global(v: var int): int =    # R7: a write to a global
  result = 0
  if v >= 0 and v < 10:
    g = 1000000000
    result = arr[v]

proc r7byref(a: Big): int =         # a value parameter is read-only: no error
  result = 0
  if a.n >= 0 and a.n < 10:
    clobber()
    result = arr[a.n]

proc r8call(): int =                # R8: any call
  result = 0
  if g >= 0 and g < 10:
    clobber()
    result = arr[g]

proc r8ptr(p: ptr int): int =       # R8: a write through a pointer
  result = 0
  if g >= 0 and g < 10:
    p[] = 1000000000
    result = arr[g]

proc r8borrowed(v: var int): int =  # R8: a write to a borrowed parameter
  result = 0
  if g >= 0 and g < 10:
    v = 1000000000
    result = arr[g]

# Fields that share their storage: a write to one, or to a part of it, is a
# write to the others.
type
  Holder = object
    a: array[4, Obj]
    n, m: int
  Overlap {.union.} = object
    x, y: Holder
    t: tuple[h: Holder]
  Variant = object of RootObj
    case c: bool
    of true: m: int
    of false: n: int
  Derived = object of Variant

proc unionPart(u: var Overlap): int =     # a part of a union's field
  result = 0
  if u.y.n >= 0 and u.y.n < 10:
    u.x.n = 1000000000
    result = arr[u.y.n]

proc unionTuple(u: var Overlap): int =    # ... with a tuple in between
  result = 0
  if u.y.n >= 0 and u.y.n < 10:
    u.t.h.n = 1000000000
    result = arr[u.y.n]

proc unionLoop(u: var Overlap): int =
  result = 0
  if u.y.n >= 0 and u.y.n < 10:
    for i in 0..1:
      result = arr[u.y.n]
      u.x.n = 1000000000

proc inheritedCase(d: var Derived): int = # the `case` of a base object
  result = 0
  if d.n >= 0 and d.n < 10:
    d.c = true
    d.m = 1000000000
    d.c = false
    result = arr[d.n]

proc inheritedCaseLoop(d: var Derived): int =
  result = 0
  if d.n >= 0 and d.n < 10:
    for i in 0..1:
      result = arr[d.n]
      d.m = 1000000000

# A store to a part of an array element is a write to the array: what shares
# storage with the array or is computed from it is lost.
func total(h: Holder): int =
  result = 0
  for i in 0..3: result = result + h.a[i].n

proc elemOpaque(h: var Holder): int =     # a value computed from the elements
  result = 0
  if total(h) >= 0 and total(h) < 10:
    h.a[0].n = 1000000000
    result = arr[total(h)]

proc elemUnion(u: var Overlap): int =     # a union above the array
  result = 0
  if u.y.n >= 0 and u.y.n < 10:
    u.t.h.a[0].n = 1000000000
    result = arr[u.y.n]

proc clobberBoth(x: var int; p: ptr Holder) =
  x = 1
  p.n = 1000000000

proc elemVarArg(): int =                  # the callee writes the sibling
  var h = Holder(n: 1)
  let p = addr h
  result = 0
  if h.n >= 0 and h.n < 10:
    for i in 0..1:
      result = arr[h.n]
      clobberBoth(h.a[0].n, p)

# In a loop, a `proc` handed a part of a shared variable may write the rest of
# it, so a fact from before the loop does not reach the next iteration.
proc loopVarField(): int =
  var h = Holder(n: 1, m: 1)
  let p = addr h
  result = 0
  if h.n >= 0 and h.n < 10:
    for i in 0..1:
      result = arr[h.n]
      clobberBoth(h.m, p)

proc clobberElem(x: var Obj; p: ptr Holder) =
  x.n = 1
  p.n = 1000000000

proc loopVarElem(): int =
  var h = Holder(n: 1)
  let p = addr h
  result = 0
  if h.n >= 0 and h.n < 10:
    for i in 0..1:
      result = arr[h.n]
      clobberElem(h.a[0], p)

var objs = @[Obj(n: 1), Obj(n: 2)]
proc dropObjs(x: var Obj) =
  x.n = 1
  objs = @[]

proc loopSeqElem() =                      # the bound of a slice is read once
  for i in 0 ..< objs.len: dropObjs(objs[i])

proc seqElem(i: int): int =               # ... and outside of a loop
  result = 0
  if i >= 0 and i < objs.len:
    dropObjs(objs[i])
    result = objs[i].n

# A store to a whole element is a write to the array as well.
proc wholeElemOpaque(h: var Holder): int =
  result = 0
  if total(h) >= 0 and total(h) < 10:
    h.a[0] = Obj(n: 1000000000)
    result = arr[total(h)]

proc wholeElemUnion(u: var Overlap): int =
  result = 0
  if u.y.n >= 0 and u.y.n < 10:
    u.t.h.a[0] = Obj(n: 1000000000)
    result = arr[u.y.n]

proc wholeElemLoop(h: var Holder): int =
  result = 0
  if total(h) >= 0 and total(h) < 10:
    for i in 0..1:
      result = arr[total(h)]
      h.a[0] = Obj(n: 1000000000)

iterator parts(h: var Holder): var int =
  yield h.n
  yield h.m

proc loopVarIter(): int =                 # an iterator is handed the variable
  var h = Holder(n: 1, m: 1)
  result = 0
  if h.n >= 0 and h.n < 10:
    for i in 0..1:
      result = arr[h.n]
      for x in parts(h): x = 1000000000
