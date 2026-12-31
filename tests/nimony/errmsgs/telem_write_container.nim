# A write to an element goes through a temp that stands for `s[i]`. It changes
# `s` all the same: what an opaque `func` said about `s` is stale, before the
# next iteration of a loop too. `s.len` stays.
{.feature: "staticContracts".}

type
  Cell = object
    val: int
  Row = object
    cells: seq[Cell]
  Group = object
    items: seq[int]
    n: int

func total(s: seq[Cell]): int =
  result = 0
  for i in 0 ..< s.len:
    if result <= 1000 and s[i].val >= 0 and s[i].val <= 1000:
      result = result + s[i].val

func rows(s: seq[Row]): int =
  result = 0
  for i in 0 ..< s.len:
    if result <= 1000 and s[i].cells.len <= 1000:
      result = result + s[i].cells.len

func sum(s: seq[int]): int =
  result = 0
  for i in 0 ..< s.len:
    if result <= 1000 and s[i] >= 0 and s[i] <= 1000:
      result = result + s[i]

func members(g: Group): var seq[int] = g.items

func bump(c: var Cell) =
  c.val = 5

func shrink(r: var Row) =
  r.cells.shrink 0

func storeInLoop(s: var seq[Cell]; n: int) =
  if s.len > 0 and total(s) < 4:
    var i = 0
    while i < n:
      {.assert: s.len > 0.}
      {.assert: total(s) < 4.} # error
      s[0].val = 100
      inc i

func incInLoop(s: var seq[Cell]; n: int) =
  if s.len > 0 and total(s) < 4:
    for i in 0 ..< n:
      {.assert: s.len > 0.}
      {.assert: total(s) < 4.} # error
      inc s[0].val

func callInLoop(s: var seq[Cell]; n: int) =
  if s.len > 0 and total(s) < 4:
    for i in 0 ..< n:
      {.assert: s.len > 0.}
      {.assert: total(s) < 4.} # error
      bump(s[0])

func callOnElement(s: var seq[Cell]) =
  if s.len > 0 and total(s) < 4:
    bump(s[0])
    {.assert: s.len > 0.}
    {.assert: total(s) < 4.} # error

func callOnRow(s: var seq[Row]) =
  if s.len > 0 and rows(s) < 4:
    shrink(s[0])
    {.assert: s.len > 0.}
    {.assert: rows(s) < 4.} # error

func untouched(s: var seq[Cell]; t: seq[Cell]; n: int) =
  if s.len > 0 and total(t) < 4:
    for i in 0 ..< n:
      {.assert: total(t) < 4.}
      s[0].val = 100
      bump(s[0])
    {.assert: total(t) < 4.}

func incElement(s: var seq[int]) =
  if s.len > 0 and sum(s) < 4:
    inc s[0]
    {.assert: s.len > 0.}
    {.assert: sum(s) < 4.} # error

func addToElement(g: var Group; n: int) =
  if g.items.len > 0 and g.n < 4 and sum(g.items) < 4:
    g.items[0] += n
    {.assert: g.items.len > 0.}
    {.assert: g.n < 4.}
    {.assert: sum(g.items) < 4.} # error

func storeToResult(g: var Group) =
  if g.items.len > 0:
    members(g) = @[]
    {.assert: g.items.len > 0.} # error
