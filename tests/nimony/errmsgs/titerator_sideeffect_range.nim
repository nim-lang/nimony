proc next(i: Natural): Natural = i
proc address(p: ptr int): ptr int = p
iterator spans(): int =
  var i: Natural = next(0)
  yield i
func pick(b: bool; q: ptr int): int =
  var i: Natural = if b: next(1) else: 1
  let p: ptr int = address(q)
  result = i + p[]
