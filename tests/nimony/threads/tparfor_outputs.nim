## The `x[i]` writes of a `seq` output the `||` checker accepts (`tparfor`
## covers arrays): an assignment, `inc` and `+=`.
import std / [parfor, syncio]

proc main =
  const N = 100_000
  var x = newSeq[int](N)
  var y = newSeq[int](N)
  for i in 0 || (N-1):
    inc x[i]
    x[i] += 2
    y[i] = i
  var bad = 0
  for k in 0 ..< N:
    if x[k] != 3 or y[k] != k: inc bad
  echo bad

main()
