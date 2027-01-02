# The arguments of an iterator are evaluated once, when the loop begins, like
# those of any call. A plain value is a copy (#3821); what the iterator reads
# through the caller's storage is borrowed, see `titer_param_borrow` (#3425).

import std/[syncio, deques]

proc countingReadsBoundOnce =
  var n = 3
  var count = 0
  for i in 0 ..< n:
    inc count
    n = 10
  echo count

proc growBound(s: var seq[int]) =
  # `s[0]` is read before the body moves the storage of `s`.
  var rounds = 0
  for i in 0 ..< s[0]:
    inc rounds
    if rounds == 1:
      for k in 0 ..< 100: s.add 0
    if rounds > 50: break
  echo "rounds ", rounds, ", s[0] ", s[0]

proc growNested(s: var seq[int]) =
  var rounds = 0
  for a in 0 ..< 2:
    for i in 0 ..< s[a]:
      inc rounds
      if rounds == 1:
        for k in 0 ..< 1000: s.add 0
      if rounds > 50: break
  echo "nested ", rounds

type
  Limits = object
    first, last: int

iterator span(x: Limits): int =
  for i in x.first .. x.last:
    yield i

proc growPlainObject =
  var s = @[Limits(first: 2, last: 5)]
  var k = 0
  var rounds = 0
  for x in span(s[k]):
    inc rounds
    if rounds == 1:
      for j in 0 ..< 100: s.add Limits(first: 0, last: 0)
    if rounds > 50: break
  echo "span ", rounds

proc writeThrough =
  # A `var` loop variable points into the argument itself.
  var ds = @[initDeque[int](), initDeque[int]()]
  ds[1].addLast 1
  ds[1].addLast 2
  var k = 1
  for x in items(ds[k]): x = x * 10
  echo ds[1][0], " ", ds[1][1]

type
  Res = object
    n: int

proc `=destroy`(r: Res) = discard
proc `=wasMoved`(r: var Res) = r.n = 0
proc `=copy`(dest: var Res; src: Res) {.error.}

iterator upto(r: Res): int =
  for i in 0 ..< r.n: yield i

proc notCopyable =
  # Borrowing makes no copy.
  var s: seq[Res] = @[]
  s.add Res(n: 3)
  var k = 0
  var sum = 0
  for i in upto(s[k]): sum = sum + i
  echo "sum ", sum

countingReadsBoundOnce()
var grown = @[6, 0, 0, 0]
growBound grown
var nested = @[3, 4]
growNested nested
growPlainObject()
writeThrough()
notCopyable()
