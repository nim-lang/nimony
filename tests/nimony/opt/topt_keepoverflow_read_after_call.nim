import std/syncio

# `overflowFlag()` read where a call may have run since the last signed
# operation, on some path: the callee, once spliced in, leaves the flag at its
# own verdict, so the read is rejected.

func addChk(x, y: int): int {.inline.} =
  {.keepOverflowFlag.}:
    result = x + y
    if overflowFlag(): result = -1

proc viaUserInline(big, k: int): int =
  result = 0
  {.keepOverflowFlag.}:
    let a = big * k
    let b = addChk(1, k)
    if overflowFlag(): result = 1000
    result += a + b

proc viaOneArm(big, k: int; c: bool): int =
  result = 0
  {.keepOverflowFlag.}:
    var a = big * k
    if c:
      a = addChk(a, 1)
    if overflowFlag(): result = 1000
    result += a

proc viaBackEdge(big, k: int): int =
  result = 0
  {.keepOverflowFlag.}:
    var a = big * k
    var i = 0
    while i < k:
      if overflowFlag(): result = 1000
      a = a * k
      result = addChk(a, i)
      inc i

proc viaHandler(big, k: int): int =
  result = 0
  {.keepOverflowFlag.}:
    try:
      let a = big * k
      result = addChk(a, 1)
    except:
      if overflowFlag(): result = 1000

proc viaDestroy(big, k: int): int =
  result = 0
  {.keepOverflowFlag.}:
    let a = big * k
    block:
      var s = @[k]
      result = s[0]
    if overflowFlag(): result = 1000
    result += a

proc viaCopy(big: int; s: seq[int]): int =
  result = 0
  {.keepOverflowFlag.}:
    let a = big * 2
    var t = s
    if overflowFlag(): result = 1000
    t[0] = a

echo viaUserInline(1, 2), viaOneArm(1, 2, true), viaBackEdge(1, 2), viaHandler(1, 2), viaDestroy(1, 2), viaCopy(1, @[1])
