import std/syncio

# An integer literal of more than 28 bits takes several NIF tokens. The rewriter
# compared only the first one, so 268435457 (2^28 + 1) was "the same" as 1 and
# `268435457 - 1` was rewritten to 0 by the `x - x` rule (#3709).

func difference(a, b: int): int {.inline.} = a - b

proc twoTokens =
  let d = difference(268435457, 1)
  echo d

proc twoTokensNegative =
  let d = difference(-268435455, 1)
  echo d

proc threeTokens =
  let d = difference(72057594037927941, 5)
  echo d

proc bothWide =
  let d = difference(72057594306363393, 268435457)
  echo d

proc trulyTheSame =
  let d = difference(268435457, 268435457)
  echo d

twoTokens()
twoTokensNegative()
threeTokens()
bothWide()
trulyTheSame()
