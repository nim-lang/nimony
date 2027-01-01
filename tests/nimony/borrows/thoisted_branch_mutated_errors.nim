# `show(s[0], (if c: clear(s) else: 0))`: nothing that runs after the address of
# `s[0]` was taken may write `s`, be it in a branch, a condition or a statement.

type Item = object
  n: int

proc clear(s: var seq[int]): int =
  s.shrink 0
  result = 1
proc grow(s: var seq[Item]): int =
  s.add Item(n: 1)
  result = 1
proc add2(a, b: int): int = a + b
proc use(x: int) = discard

proc bad(s: var seq[int]; c: bool; k: int) =
  use add2(s[0], (if c: clear(s) else: 0))
  use add2(s[0], (if c: 0 else: clear(s)))
  use add2(s[0], (case k
    of 0: clear(s)
    else: 0))
  use add2(s[0], (if c: (if k == 0: 1 else: clear(s)) else: 0))
  use add2(s[0], 1 + (if c: clear(s) else: 0))
  use s[0] + (if c: clear(s) else: 0)
  if s[0] == (if c: clear(s) else: 0): discard

proc badStmts(s: var seq[int]; c: bool) =
  use add2(s[0], (s = @[]; 1))
  use add2(s[0], (discard clear(s); 1))
  use add2(s[0], (if clear(s) == 1: 1 else: 0))
  use add2(s[0], (if c: (discard clear(s); 1) else: 0))
  use s[0] + (s = @[]; 1)
  var t = @[@[1]]
  use add2(t[0][0], (t[0] = @[]; 1))

proc badDest(s: var seq[Item]; c: bool) =
  s[0].n = 1 + (if c: grow(s) else: 0)
  s[0].n = (s = @[]; 1)
  s[0].n = (if grow(s) == 1: 1 else: 0)

proc fine(s, t: var seq[int]; c: bool) =
  use add2(s[0], (if c: clear(t) else: 0))
  use add2(s[0], (if c: s[1] else: 0))
  use add2((if c: clear(s) else: 0), s[0])
  let y = if c: clear(s) else: 0
  use add2(s[0], y)
  var z: int
  if c: z = clear(s)
  else: z = 0
  use add2(s[0], z)
  use add2(s[0], (t = @[]; 1))
  use add2((s = @[]; 1), s[0])
  s = @[1]
  use s[0]
  var i = 0
  use add2(s[i], (inc i; i))
  if (if c: clear(s) else: 0) == 1:
    use add2(s[0], 1)

var s = @[1, 2]
bad s, false, 1
