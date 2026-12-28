# #2689: `result = result` after an early `return result` made copyprop
# rename the tail `ret` to a deleted temporary.
import std/syncio
type Box = ref object
  v: string

func mk(s: string): Box = Box(v: s)

func pick(op: string): Box =
  result = mk(op)
  if op == "t":
    return result
  result          # implicit tail result

proc main() =
  echo pick("t").v
  echo pick("x").v

main()

# `p = addr p[1]` steps `p` once: a later read of `p` must not become another
# `addr p[1]`.
type Ints = ptr UncheckedArray[int32]

proc step(a: ptr int32; k: int): int {.noinline.} =
  var p = a
  p = addr cast[Ints](p)[k]
  result = int(p[])

proc stepInBranch(a: ptr int32; c: bool): int {.noinline.} =
  var p = a
  if c:
    p = addr cast[Ints](p)[2]
    result = int(p[])
  else:
    result = -int(p[])

proc storeNext(a: ptr int32) {.noinline.} =
  var p = a
  p = addr cast[Ints](p)[1]
  p[] = 77'i32

proc walk(a: ptr int32; n: int): int {.noinline.} =
  var p = a
  result = 0
  for i in 0..<n:
    result = result * 10 + int(p[])
    p = addr cast[Ints](p)[1]
    result = result * 10 + int(p[])

proc steps() =
  var w = [1'i32, 2, 3, 4, 5, 6, 7, 8]
  let p = addr w[0]
  echo step(p, 1), " ", stepInBranch(p, true), " ", stepInBranch(p, false),
    " ", walk(p, 3)
  storeNext(p)
  echo w[0], " ", w[1], " ", w[2]

steps()
