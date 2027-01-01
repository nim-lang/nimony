# Writing through a `system.linear` indexed accessor (`[]` returning `var T` or
# `[]=`) modifies only element storage and preserves container `len` and sibling
# fields of an enclosing object.
{.feature: "staticContracts".}

import std/assertions

type
  Pair = object
    a, b: int
  Dir = object
    records: seq[Pair]
    count: int

func setPair(s: var seq[Pair]; i, a, b: int) {.ensures: s.len == old(s.len).} =
  if i >= 0 and i < s.len:
    s[i].a = a
    s[i].b = b

func setDirPair(d: var Dir; i, a, b: int) {.ensures: d.records.len == old(d.records.len).} =
  if i >= 0 and i < d.records.len and d.count > 0:
    d.records[i].a = a
    d.records[i].b = b
    {.assert: d.count > 0.}

func replaceDirPair(d: var Dir; i, a, b: int) {.ensures: d.records.len == old(d.records.len).} =
  if i >= 0 and i < d.records.len and d.count > 0:
    d.records[i] = Pair(a: a, b: b)
    {.assert: d.count > 0.}

func setOpenPair(oa: var openArray[Pair]; i, a, b: int) =
  if i >= 0 and i < oa.len:
    oa[i].a = a
    oa[i].b = b

func fillDirPairs(d: var Dir; a, b: int) {.ensures: d.records.len == old(d.records.len).} =
  if d.count > 0:
    for i in 0 ..< d.records.len:
      d.records[i].a = a
      d.records[i].b = b
    {.assert: d.count > 0.}

var s = @[Pair(a: 0, b: 0), Pair(a: 1, b: 1)]
setPair(s, 1, 10, 20)
if s.len == 2:
  assert s[1].a == 10 and s[1].b == 20
else:
  assert false

var d = Dir(records: @[Pair(a: 0, b: 0)], count: 1)
setDirPair(d, 0, 30, 40)
if d.records.len == 1:
  assert d.records[0].a == 30 and d.records[0].b == 40
else:
  assert false

replaceDirPair(d, 0, 70, 80)
if d.records.len == 1:
  assert d.records[0].a == 70 and d.records[0].b == 80
else:
  assert false

var arr = [Pair(a: 0, b: 0), Pair(a: 0, b: 0)]
setOpenPair(arr, 0, 50, 60)
assert arr[0].a == 50 and arr[0].b == 60

fillDirPairs(d, 90, 95)
if d.records.len == 1:
  assert d.records[0].a == 90 and d.records[0].b == 95
else:
  assert false
