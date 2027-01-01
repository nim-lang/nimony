# `B(s[0]).x = grow(s)` stores through the address of `s[0]`, which `grow` frees.
type
  B = object of RootObj
    x: int
  D = object of B

proc grow(s: var seq[D]): int =
  s.add D()
  result = 21

proc plain(s: var seq[D]) =
  if s.len > 0:
    s[0].x = grow(s)

proc asBase(s: var seq[D]) =
  if s.len > 0:
    B(s[0]).x = grow(s)
