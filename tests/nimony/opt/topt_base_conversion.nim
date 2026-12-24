# A derived object that is passed as `var Base`, or read or written through a
# conversion to its base, is a location like any other: each proc below has one
# pass that must see the read, the write or the taken address.
import std/syncio
type
  Ints = ptr UncheckedArray[int]
  S {.inheritable, pure.} = object
    id, n: int
  D = object of S
    b, c: int
  H {.inheritable.} = object
    id: int
  HD = object of H
  Sel = object
    i: uint8
proc setId(x: var S; v: int) {.noinline.} = x.id = v
proc reset(x: var H) = x.id = 0
proc words(x: var S): Ints {.noinline.} = cast[Ints](addr x)

proc copy() =
  # copy propagation: `tmp` is not `d`
  var d = HD(id: 80)
  var tmp = d
  reset d
  var tmp2 = tmp
  echo "copy ", tmp2.id, " ", d.id

proc unswitchCall(n: int): int {.noinline.} =
  # loop unswitching: the condition changes in the loop
  var d = D(id: 1)
  result = 0
  for i in 0..<n:
    if d.id == 1: result += 10
    else: result += 1
    if i == 1: setId d, 2

proc unswitchStore(n: int): int {.noinline.} =
  var d = D(id: 1)
  result = 0
  for i in 0..<n:
    if d.id == 1: result += 10
    else: result += 1
    if i == 1: S(d).id = 2

proc offset(a: Ints; n: int): int {.noinline.} =
  # induction variables: `d.id` is no loop invariant
  var d = D(id: 0)
  result = 0
  var i = 0
  while i < n:
    result += a[i + d.id]
    if i == 1: setId d, 2
    inc i

proc fill() =
  # memory idioms: the stores reach the bound `d.n`
  var d = D(id: 1, n: 4, b: 2, c: 3)
  let p = words(d)
  var i = 0
  while i < d.n:
    p[i] = 0
    inc i
  echo "fill ", i, " ", d.b, " ", d.c

proc forged(d: var D; a: int): int {.noinline.} =
  # common subexpressions: the store goes through a pointer
  let p = cast[ptr D](a)
  let x = d.id + d.b
  S(p[]).id = 50
  result = x * 1000 + d.id + d.b

proc element(t: ptr Sel; z: int): int {.noinline.} =
  # common subexpressions: the load also reads its index (`uint8`: no bounds
  # check hides the load)
  var a = default(array[uint8, D])
  a[0u8].id = z
  a[1u8].id = z + 3
  let x = S(a[t.i]).id * 3 + S(a[t.i]).id
  t.i = 1u8
  result = x * 100 + S(a[t.i]).id * 3 + S(a[t.i]).id

proc make(p: ptr S): D {.noinline.} =
  result = D(id: 1)
  result.b = p.id

proc resultBuffer() =
  # native: `d` can be read while the call builds its result
  var d = D(id: 9)
  let p = addr S(d)
  d = make(p)
  echo "result ", d.b

proc setInline(d: var D; v: int): int {.inline.} =
  S(d).id = 50
  result = v

proc setInlinePtr(p: ptr D; v: int): int {.inline.} =
  S(p[]).id = 50
  result = v

proc inlinePath() =
  # inliner: `v` is a copy, the callee writes `d.id` through a pointer
  var d = D(id: 7)
  echo "inline path ", setInline(d, d.id), " ", d.id

proc inlineDeref(p: ptr D): int {.noinline.} =
  # inliner: the same for an argument that is itself read through a pointer
  let ip = addr p.id
  result = setInlinePtr(p, ip[])

proc readId(d: D): int {.noinline.} = d.id

proc derived(z: int): int {.noinline.} =
  # copy propagation: `q` points into `v`, so `w` is not `v`
  var v = D(id: z)
  let p = addr v
  let q = addr S(p[]).id
  let w = v
  q[] = 50
  result = readId(w) * 1000 + readId(v)

proc main() =
  copy()
  echo "unswitch ", unswitchCall(6), " ", unswitchStore(6)
  var a = [1, 2, 3, 4, 5, 6, 7, 8]
  echo "offset ", offset(cast[Ints](addr a), 6)
  fill()
  var d = D(id: 1, b: 2)
  echo "forged ", forged(d, cast[int](addr d))
  var t = Sel(i: 0u8)
  echo "element ", element(addr t, 1)
  resultBuffer()
  inlinePath()
  d = D(id: 7)
  echo "inline deref ", inlineDeref(addr d), " ", d.id
  echo "derived ", derived(7)
main()
