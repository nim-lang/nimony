# Every way out of a `try` with a `finally` destroys the heap locals of the body
# once, and what it takes along (a value, a raise code, a `ref` error) survives
# them.
{.feature: "canraise".}
import std/assertions

type Boom = ref object of Exception
func heap(s: string): string = s & " on the heap, longer than an inline string"
proc fail(x: int) {.raises.} =
  if x == 3: raise ValueError
iterator withFinally(n: int): int =
  try:
    let own = heap("iterator")
    for i in 0..<n:
      if own.len > 0: yield i
  finally: discard
iterator closureIter(s: string): int {.closure.} =
  for i in 0 ..< s.len: yield i

proc body(k: int): string {.raises.} =
  result = heap("result")
  for i in 0..2:
    let outer = heap("outer")
    try:
      let a = heap("a")
      case k
      of 0: return a & outer
      of 1: break
      of 2: continue
      of 3: fail(k)
      of 4:
        var codes = @[ValueError, IndexError]
        raise codes[1]
      else: result.add a
    finally:
      let f = heap("finally")
      result.add f
proc inLoops(k: int): string =
  let borrowed = heap("borrowed")
  for x in withFinally(3):
    for y in closureIter(borrowed):
      let v = heap("v")
      if x + y == k: return v
  return ""
proc captured(k: int): string =
  result = heap("captured")
  let f = proc () {.closure.} = result.add "!"
  for x in withFinally(3):
    f()
    let v = heap("v")
    if x == k: return v
proc refError() {.raises: Boom.} =
  let guard = heap("guard")
  try:
    let msg = heap("boom")
    raise Boom(msg: msg)
  finally:
    try: raise Boom(msg: guard)
    except Boom: discard
proc main() =
  for k in 0..5:
    try:
      let s = body(k)
      assert s.len > 0
    except ErrorCode as e: assert e == (if k == 3: ValueError else: IndexError)
  assert inLoops(2) == heap("v")
  assert captured(1) == heap("v")
  assert captured(5).len > 0
  try: refError()
  except Boom as e: assert e.msg == heap("boom")
main()
