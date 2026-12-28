# https://github.com/planetis-m/nimony-bugs-llms/issues/1268
# An object passed by reference is never written by the callee, but what its
# pointer fields point to can be: a load through them must be repeated.
import std/syncio

type
  B = object
    a, b: int
  H = object
    p: ptr B
    x, y, z, w: int

proc store(h: H) {.noinline.} = h.p.a = 5
proc forward(h: H) {.noinline.} = store(h)
proc bump(h: H) {.noinline.} = h.p.a = h.p.a + 1
proc peek(h: H): int {.noinline.} = h.p.a + h.x

proc other(p: ptr B; h: H): int {.noinline.} =
  let x = p.a * 3 + p.b
  store(h)
  result = x * 1000 + p.a * 3 + p.b

proc forwarded(p: ptr B; h: H): int {.noinline.} =
  let x = p.a * 3 + p.b
  forward(h)
  result = x * 1000 + p.a * 3 + p.b

proc field(h: H): int {.noinline.} =
  let x = h.p.a * 3 + h.p.b
  store(h)
  result = x * 1000 + h.p.a * 3 + h.p.b

proc element(hs: array[3, H]): int {.noinline.} =
  let x = hs[1].p.a
  store(hs[1])
  result = x * 1000 + hs[1].p.a

proc loop(p: ptr B; h: H): int {.noinline.} =
  result = 0
  for i in 0 ..< 3:
    result = result * 10 + p.a
    bump(h)

# Controls: the object's own fields keep their values, and a callee that only
# reads changes nothing.
proc ownFields(h: ptr H): int {.noinline.} =
  let x = h.x * 10 + h.w
  store(h[])
  result = x * 1000 + h.x * 10 + h.w

proc readOnly(p: ptr B; h: H): int {.noinline.} =
  let x = p.a * 3 + p.b
  let y = peek(h)
  result = x * 1000 + p.a * 3 + p.b + y

proc main() =
  var g = B(a: 1, b: 2)
  var h = H(p: addr g, x: 3, y: 0, z: 0, w: 4)
  echo "other ", other(addr g, h); g.a = 1
  echo "forwarded ", forwarded(addr g, h); g.a = 1
  echo "field ", field(h); g.a = 1
  echo "element ", element([h, h, h]); g.a = 1
  echo "loop ", loop(addr g, h); g.a = 1
  echo "ownFields ", ownFields(addr h); g.a = 1
  echo "readOnly ", readOnly(addr g, h)

main()
