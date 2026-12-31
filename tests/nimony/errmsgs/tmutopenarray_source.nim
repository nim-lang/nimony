# A `MutOpenArray` can only be made from a mutable container, and an element of
# an `openArray` cannot be handed out as `var` (#3591).
proc fill(a: var openArray[int]) = a[0] = 1

let s = @[1]
fill(s)
proc plainParam(a: seq[int]) = fill(a)
proc replaceView(dest: var openArray[char]; other: var openArray[char]) =
  dest = other
func elem(x: openArray[int]): var int = x[0]
iterator chars(s: string): var char =
  for c in items(toOpenArray(s)): yield c
