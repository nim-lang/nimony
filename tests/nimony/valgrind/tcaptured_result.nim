# A captured `result` is returned from the closure environment: it is read
# before the environment is freed.
import std/assertions

func heap(s: string): string = s & " on the heap, longer than an inline string"

proc normalEnd(): string =
  result = heap("normal")
  let f = proc () {.closure.} = result.add "!"
  f()
proc early(k: int): string =
  result = heap("result")
  let f = proc () {.closure.} = result.add "!"
  for x in 0..2:
    f()
    let v = heap("v")
    if x == k: return v
proc anInt(k: int): int =
  result = k
  let f = proc () {.closure.} = result = result + 10
  f()
proc raising(k: int): string {.raises.} =
  result = heap("raising")
  let f = proc () {.closure.} = result.add "!"
  f()
  if k == 1: raise ValueError

proc main() =
  let a = normalEnd()
  assert a == heap("normal") & "!"
  let b = early(1)
  assert b == heap("v")
  let c = early(5)
  assert c == heap("result") & "!!!"
  assert anInt(5) == 15
  for k in 0..1:
    try:
      let d = raising(k)
      assert d == heap("raising") & "!"
    except: assert k == 1
main()
