# An integer may hold a pointer: CSE must not reuse `p.a` across a write through
# an integer that `p` was cast to, nor across one that arrives from elsewhere.

import std/syncio

type
  B = object
    a, b: int
  Box = object
    x: uint
    y: int

var g {.threadvar.}: B
var saved {.threadvar.}: uint

proc poke(u: uint) {.noinline.} = cast[ptr int](u)[] = 5
proc pokeInt(i: int) {.noinline.} = cast[ptr int](i)[] = 5
proc pokePtr(q: ptr int) {.noinline.} = q[] = 5
proc pokeBox(o: ptr Box) {.noinline.} = cast[ptr int](o.x)[] = 5
proc toInt(p: ptr B): uint {.noinline.} = cast[uint](p)
proc ident(u: uint): uint {.noinline.} = u
proc save(p: ptr B) {.noinline.} = saved = cast[uint](p)
proc make(): ptr B {.noinline.} =
  result = cast[ptr B](alloc0(sizeof(B)))
  result.a = 1

# the body casts `p` itself

proc viaUint(p: ptr B): int {.noinline.} =
  let u = cast[uint](p)
  let x = p.a
  poke(u)
  result = p.a - x

proc viaInt(p: ptr B): int {.noinline.} =
  let i = cast[int](p)
  let x = p.a
  pokeInt(i)
  result = p.a - x

proc viaArithmetic(p: ptr B): int {.noinline.} =
  let u = cast[uint](p)
  let v = u + uint(sizeof(int))
  let x = p.b
  poke(v)
  result = p.b - x

proc viaObject(p: ptr B): int {.noinline.} =
  var o = Box(x: cast[uint](p), y: 1)
  let x = p.a
  pokeBox(addr o)
  result = p.a - x

proc viaPointerAgain(p: ptr B): int {.noinline.} =
  let u = cast[uint](p)
  let x = p.a
  pokePtr(cast[ptr int](u))
  result = p.a - x

proc viaCallResult(p: ptr B): int {.noinline.} =
  let u = toInt(p)
  let x = p.a
  poke(u)
  result = p.a - x

proc viaAddrOfInteger(p: ptr B): int {.noinline.} =
  var u = cast[uint](p)
  let pu = addr u
  let x = p.a
  cast[ptr int](pu[])[] = 5
  result = p.a - x

proc inLoop(p: ptr B): int {.noinline.} =
  let u = cast[uint](p)
  result = 0
  var i = 0
  while i < 3:
    result += p.a
    poke(u)
    inc i

# the integer arrives from elsewhere

proc fromField(p: ptr B; o: ptr Box): int {.noinline.} =
  let v = o.x
  let x = p.a
  poke(v)
  result = p.a - x

proc fromGlobal(p: ptr B): int {.noinline.} =
  let v = saved
  let x = p.a
  poke(v)
  result = p.a - x

proc fromCallArg(p: ptr B; u: uint): int {.noinline.} =
  let x = p.a
  poke(ident(u))
  result = p.a - x

proc fromCallResult(p: ptr B; u: uint): int {.noinline.} =
  let v = ident(u)
  let x = p.a
  poke(v)
  result = p.a - x

proc directStore(u: uint): int {.noinline.} =
  let q = cast[ptr B](u)
  let x = q.a
  g.a = 5
  result = q.a - x

# right before integers joined, and must stay so

proc directStoreLoaded(pu: ptr uint): int {.noinline.} =
  let q = cast[ptr B](pu[])
  let x = q.a
  g.a = 5
  result = q.a - x

proc directStoreLoop(pu: ptr uint): int {.noinline.} =
  let q = cast[ptr B](pu[])
  result = 0
  for i in 0..1:
    result += q.a
    g.a = 5

proc savedByCallee(): int {.noinline.} =
  let p = make()
  save(p)
  let q = cast[ptr int](saved)
  let x = p.a
  q[] = 5
  result = p.a - x
  dealloc(p)

proc main =
  template check(name: string; call: int) =
    g = B(a: 1, b: 1)
    saved = cast[uint](addr g)
    echo name, " ", call
  var box = Box(x: cast[uint](addr g), y: 0)
  check "viaUint", viaUint(addr g)
  check "viaInt", viaInt(addr g)
  check "viaArithmetic", viaArithmetic(addr g)
  check "viaObject", viaObject(addr g)
  check "viaPointerAgain", viaPointerAgain(addr g)
  check "viaCallResult", viaCallResult(addr g)
  check "viaAddrOfInteger", viaAddrOfInteger(addr g)
  check "inLoop", inLoop(addr g)
  check "fromField", fromField(addr g, addr box)
  check "fromGlobal", fromGlobal(addr g)
  check "fromCallArg", fromCallArg(addr g, cast[uint](addr g))
  check "fromCallResult", fromCallResult(addr g, cast[uint](addr g))
  check "directStore", directStore(cast[uint](addr g))
  check "directStoreLoaded", directStoreLoaded(addr saved)
  check "directStoreLoop", directStoreLoop(addr saved)
  check "savedByCallee", savedByCallee()

main()
