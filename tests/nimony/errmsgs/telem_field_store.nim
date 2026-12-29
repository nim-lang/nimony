# 1. A user-defined `[]` without `.linear` may alias a field of its container,
#    so storing through it must still invalidate derived facts on that container.
# 2. A write through a `.linear` accessor still changes element contents, so
#    opaque `func` facts over the whole container (`sum(s) < 4`) must be dropped.
# 3. The same holds for a write through a `var openArray`, whose `len` stays.
{.feature: "staticContracts".}

type
  Cell = object
    val: int
  Box = object
    cell: Cell

func `[]`(b: var Box; i: int): var Cell =
  result = b.cell

func badBox(b: var Box) =
  if b.cell.val > 0:
    b[0].val = -1
    {.assert: b.cell.val > 0.}

func sumCells(s: seq[Cell]): int =
  result = 0
  for i in 0 ..< s.len:
    if result <= 1000 and s[i].val >= 0 and s[i].val <= 1000:
      result = result + s[i].val

func badLinearOpaque(s: var seq[Cell]) =
  if s.len > 0 and sumCells(s) < 4:
    s[0].val = 100
    {.assert: sumCells(s) < 4.}

func sumView(s: openArray[Cell]): int =
  result = s.len

func badViewOpaque(oa: var openArray[Cell]) =
  if oa.len > 0 and sumView(oa) < 4:
    oa[0].val = 100
    {.assert: oa.len > 0.}
    {.assert: sumView(oa) < 4.}
