import std/syncio

# `overflowFlag()` read after a call: the callee, once spliced in, leaves the
# flag at its own verdict, so the read is rejected.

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

echo viaUserInline(1, 2)
