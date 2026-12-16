import std/syncio

# `newSeq`'s size computation is a `keepOverflowFlag` block too.

proc viaNewSeq(big, k: int): int =
  result = 0
  {.keepOverflowFlag.}:
    let a = big * k
    var s = newSeq[int](k)
    if overflowFlag(): result = 1000
    s[0] = a
    result += s[0]

echo viaNewSeq(1, 2)
