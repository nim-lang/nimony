## A shared `seq` or array passed to a `var openArray` parameter is written
## as a whole, through the hidden `toOpenArray` view; reading one through a
## plain `openArray` parameter or `items` is not a write.
import std / [parfor, syncio]

proc bump(a: var openArray[int]) = inc a[0]
proc sum(a: openArray[int]): int =
  result = 0
  for e in items(a): result += e

proc main =
  var x = newSeq[int](4)
  var y: array[4, int] = [0, 0, 0, 0]
  var z = newSeq[int](4)
  var r: array[8, int] = [0, 0, 0, 0, 0, 0, 0, 0]
  for i in 0 ||< 8:
    bump(x)
    for e in mitems(y):
      inc e
    r[i] = sum(z)
    for e in items(z):
      r[i] += e
  echo x[0], y[0], r[0]

main()
