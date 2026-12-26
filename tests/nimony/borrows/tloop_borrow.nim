# Borrows a loop does not carry over.

proc rebound(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  var i = 0
  while i < n:
    v = toOpenArray(s)
    if v.len > 0: discard v[0]
    v = toOpenArray(t)
    inc i
  s.add 5
  if v.len > 0: discard v[0]

proc ownView(n: int) =
  var s = @[1, 2]
  var i = 0
  while i < n:
    block:
      let v = toOpenArray(s)
      if v.len > 0: discard v[0]
    s.add i
    inc i

proc leftBefore(n: int) =
  var s = @[1, 2]
  var t = @[3]
  var v = toOpenArray(t)
  while true:
    if n > 0: break
    v = toOpenArray(s)
    return
  s.add 5
  if v.len > 0: discard v[0]

rebound(2)
ownView(2)
leftBefore(1)
