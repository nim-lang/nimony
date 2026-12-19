# A `.passive` iterator's body is lambda-lifted like a proc's: a closure in
# it may capture its locals and parameters, and a proc may be passed or
# assigned where a closure is expected.
import std/syncio

iterator capturesLocal(n: int): int {.passive, sideEffect.} =
  var acc = n
  let f = proc (x: int): int {.closure.} = x + acc
  yield f(1)
  acc = 100
  yield f(2)

iterator capturesParam(n: int): int {.passive, sideEffect.} =
  let f = proc (x: int): int {.closure.} = x + n
  let r = f(1)
  yield r

proc inc1(x: int): int = x + 1
proc apply(f: proc (x: int): int {.closure.}; v: int): int = f(v)

iterator procAsClosure(n: int): int {.passive, sideEffect.} =
  yield apply(inc1, n)
  let h: proc (x: int): int {.closure.} = inc1
  yield h(n * 10)

for x in capturesLocal(5): echo x
for x in capturesParam(5): echo x
for x in procAsClosure(5): echo x
