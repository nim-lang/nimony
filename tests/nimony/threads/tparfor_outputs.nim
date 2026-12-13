## The writes of a `seq` output a `||<` body may do (`tparfor` covers arrays):
## an assignment, `inc`, `+=`, a `var` argument, from an inner loop too, and
## reads of the element written and of inputs at any index.
import std / [parfor, syncio]

func bump(x: var int) = inc x

proc main =
  const N = 100_000
  var input = newSeq[int](N + 1)
  for k in 0 ..< N + 1: input[k] = k
  var x = newSeq[int](N)
  for i in 0 ||< N:
    inc x[i]
    x[i] += 2
    bump x[i]
    x[i] = x[i] + input[i] + input[i + 1]
    for j in 0 ..< 3:
      x[i] = x[i] + j
  var bad = 0
  for k in 0 ..< N:
    if x[k] != 4 + 2*k + 1 + 3: inc bad
  echo bad

main()
