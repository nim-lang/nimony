# A coroutine keeps the closure an imported proc returns, or passes it on.
import std/syncio
import deps/mclosurefactory

iterator plain(): int {.closure, sideEffect.} =
  let h = adder(10)
  yield h(1)
  yield h(2)

iterator passivePlain(): int {.passive, sideEffect.} =
  let h = adder(20)
  yield h(1)
  yield h(2)

iterator iterValue(): int {.closure, sideEffect.} =
  let numbers = numbersFrom(5)
  for x in numbers(): yield x

iterator nested(): int {.closure, sideEffect.} =
  let make = maker(1)
  let h = make(30)
  yield h(1)
  yield h(2)

iterator inArray(): int {.closure, sideEffect.} =
  for h in [adder(40), adder(50)]: yield h(1)

iterator structural(): int {.closure, sideEffect.} =
  let p = adderAndArg(60)
  yield p.h(1)
  yield p.arg
  let a = adders(70)
  yield a[0](1)
  yield a[1](1)

iterator branches(c: bool): int {.closure, sideEffect.} =
  let h = if c: adder(80) else: adder(90)
  yield h(1)
  yield h(2)

iterator raising(): int {.closure, sideEffect.} =
  try:
    let h = checkedAdder(100)
    yield h(1)
    let g = checkedAdder(-1)
    yield g(1)
  except:
    yield -1

for x in plain(): echo "plain ", x
for x in passivePlain(): echo "passive ", x
for x in iterValue(): echo "iterator value ", x
for x in nested(): echo "nested ", x
for x in inArray(): echo "array literal ", x
for x in structural(): echo "structural ", x
for x in branches(true): echo "branch ", x
for x in branches(false): echo "branch ", x
for x in raising(): echo "raising ", x

proc passiveCaller() {.passive.} =
  let h = adder(110)
  echo "argument ", callWithOne(h)
  echo "argument ", callWithOne(adder(120))

passiveCaller()
