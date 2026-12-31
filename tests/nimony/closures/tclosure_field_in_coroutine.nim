# A coroutine keeps an object with closure fields.
import std/syncio
import deps/mclosureindefaults

type
  OwnWithNil = object
    arg: int
    h: nil Handler = nil

proc ownWithNil(k: int): OwnWithNil = OwnWithNil(arg: k, h: adder(k))

iterator fields(): int {.closure, sideEffect.} =
  let o = everything(10)
  yield o.inherited(0)
  let numbers = o.numbers
  for x in numbers(): yield x
  yield o.pair.h(0)
  yield o.handlers[0](0)
  yield o.handlers[1](0)
  yield o.nested.h(0)

iterator declaredDefault(): int {.closure, sideEffect.} =
  let o = withDefault(20)
  yield o.arg
  yield o.h(21)

iterator nilDefault(): int {.closure, sideEffect.} =
  let o = withNil(30)
  yield o.arg
  let h = o.h
  if h != nil: yield h(1)

iterator ownNilDefault(): int {.closure, sideEffect.} =
  let o = ownWithNil(40)
  yield o.arg
  let h = o.h
  if h != nil: yield h(1)

for x in fields(): echo "field ", x
for x in declaredDefault(): echo "declared default ", x
for x in nilDefault(): echo "nil default ", x
for x in ownNilDefault(): echo "own nil default ", x

proc passiveCaller() {.passive.} =
  let o = withNil(50)
  echo "passive ", o.arg
  let h = o.h
  if h != nil: echo "passive ", h(1)

passiveCaller()
