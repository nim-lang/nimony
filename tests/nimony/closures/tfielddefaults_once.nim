# A field default is evaluated once per construction, also for an object that
# lives in a closure environment or a coroutine frame.
import std/syncio
{.feature: "assumeSync".}

var ticks = 0

proc tick(): int =
  ticks += 1
  result = ticks

type
  Ticking = object
    a: int = tick()
  InClosure = object
    a: int = (var z = 5; z += 1; z)
  InIterator = object
    a: int = (var y = 6; y += 1; y)
  InPassive = object
    a: int = (var w = 7; inc w; w)
  Kind = enum small, big
  Variant = object
    case kind: Kind = big
    of small: x: int = 4
    of big: y: string = "yy"
    letters: set[char] = {'a', 'b'}

proc captureTicking(): proc (): int {.closure.} =
  var e = Ticking()
  result = proc (): int {.closure.} = e.a

proc captureComputed(): proc (): int {.closure.} =
  var e = InClosure()
  result = proc (): int {.closure.} = e.a

iterator ticking(): int {.closure, sideEffect.} =
  let e = Ticking()
  yield e.a
  yield e.a

iterator computed(): int {.closure, sideEffect.} =
  var e = InIterator()
  for i in 0..1:
    e.a += 1
    yield e.a

iterator variant(): int {.closure, sideEffect.} =
  let v = Variant()
  yield ord(v.kind)
  case v.kind
  of small: yield v.x
  of big: yield v.y.len
  if 'b' in v.letters: yield 9

proc nop() {.passive.} = discard

proc passiveCaller() {.passive.} =
  let t = Ticking()
  let c = InPassive()
  nop()
  echo "passive ", t.a, " ", c.a

let f = captureTicking()
echo "closure ", f(), " ", ticks
let g = captureComputed()
echo "closure ", g()
for x in ticking(): echo "iterator ", x, " ", ticks
for x in computed(): echo "iterator ", x
for x in variant(): echo "variant ", x
passiveCaller()
echo "ticks ", ticks
