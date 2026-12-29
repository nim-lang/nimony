# `s[0] + clear(s)`: the operands of a builtin operator are hoisted like the
# arguments of a call, so `s[0]` points into `s` while `clear` runs.

proc clear(s: var seq[int]): int =
  s.shrink 0
  result = 1
proc clearF(s: var seq[float]): float =
  s.shrink 0
  result = 1.0
proc use(x: int) = discard

proc arith(s: var seq[int]) =
  use s[0] + clear(s)
  use s[0] - clear(s)
  use s[0] * clear(s)
  use s[0] div clear(s)
  use s[0] and clear(s)
  use s[0] shl clear(s)
  use 1 + (s[0] + clear(s))
  use (s[0] + 1) + clear(s)
  let x = s[0] + clear(s)

proc compare(s: var seq[int]) =
  discard s[0] == clear(s)
  if s[0] < clear(s): discard
  while s[0] <= clear(s): discard
  if not (s[0] == clear(s)): discard
  if s[0] + clear(s) == 3: discard
  if 3 < s[0] + clear(s): discard
  case s[0] + clear(s)
  of 1: discard
  else: discard

proc floats(s: var seq[float]) =
  discard s[0] + clearF(s)

proc sets(s: var seq[set[char]]; c: var seq[char]) =
  proc drop(s: var seq[set[char]]): set[char] =
    s.shrink 0
    result = {}
  discard s[0] + drop(s)

proc fine(s, t: var seq[int]) =
  use clear(s) + s[0]
  use s[0] + clear(t)
  use s[0] + s[1]
  let first = s[0]
  use first + clear(s)
  var a = 1
  use a + clear(s)
  if s[0] == 1 and clear(s) == 1: discard
  while s[0] < s[1]: discard clear(s)

var s = @[1, 2]
arith s
