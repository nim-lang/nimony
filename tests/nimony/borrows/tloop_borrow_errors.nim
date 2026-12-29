# What a loop body leaves borrowed is borrowed at the head of the next
# iteration and after the loop.

proc after(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  var i = 0
  while i < n:
    v = toOpenArray(s)
    inc i
  s.add 5
  if v.len > 0: discard v[0]

proc nextIteration(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  var i = 0
  while i < n:
    s.add 5
    if v.len > 0: discard v[0]
    v = toOpenArray(s)
    inc i

proc chained(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  var w = toOpenArray(t)
  var i = 0
  while i < n:
    w = v
    v = toOpenArray(s)
    inc i
  v = toOpenArray(t)
  s.add 5
  if w.len > 0: discard w[0]

proc nested(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  var i = 0
  while i < n:
    var j = 0
    while j < n:
      v = toOpenArray(s)
      inc j
    inc i
  s.add 5
  if v.len > 0: discard v[0]

proc forLoop(n: int) =
  var line = @[0]
  var t = @[3]
  var prev = toOpenArray(t)
  for i in 1 .. n:
    line = @[i]
    if prev.len > 0: discard prev[0]
    prev = toOpenArray(line)

proc iteratesView(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  for i in 0 ..< n:
    for x in v: s.add x
    v = toOpenArray(s)

proc viaContinue(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  for i in 0 ..< n:
    try:
      s.add i
      if v.len > 0: discard v[0]
      if i == 1:
        v = toOpenArray(s)
        continue
    finally:
      discard
    v = toOpenArray(t)

type Reader = object
  data: openArray[int]

proc heldByObject(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var r = Reader(data: toOpenArray(t))
  for i in 0 ..< n:
    s.add i
    if r.data.len > 0: discard r.data[0]
    r = Reader(data: toOpenArray(s))

proc returned(p: openArray[int]; n: int): openArray[int] =
  var s = @[1, 2]
  var v = p
  for i in 0 ..< n:
    if i == 1: return v
    v = toOpenArray(s)
  result = p

after(1)
nextIteration(2)
chained(2)
nested(1)
forLoop(2)
iteratesView(2)
viaContinue(3)
heldByObject(2)
discard returned([1], 2).len
