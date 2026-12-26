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

after(1)
nextIteration(2)
chained(2)
nested(1)
