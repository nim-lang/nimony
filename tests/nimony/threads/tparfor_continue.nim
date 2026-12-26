## Test: `continue` in the body of a `||<` loop moves on to the next
## iteration (#3682). The step used to come after the body, so `continue`
## skipped it and ran the same iteration forever.
import std / [parfor, syncio]

proc total(x: seq[int]): int =
  result = 0
  for i in 0 ..< x.len:
    result = result + x[i]

proc main =
  var x = newSeq[int](100)
  for i in 0 ||< 100:
    if i == 5: continue
    x[i] = i
  echo x[5], " ", x[99], " ", total(x)

  # several chunks, each skipping some of its iterations
  var y = newSeq[int](100)
  for i in `||<`(0, 100, chunkSize = 10):
    if i mod 10 == 5: continue
    y[i] = i
  echo y[15], " ", y[99], " ", total(y)

main()
