## Negative test: once a `||<` body writes `x[i]`, reading another element
## of `x` races with the chunk that writes it.
import std / [parfor, syncio]

proc main =
  const N = 100
  var x = newSeq[int](N + 1)
  for i in 0 ||< N:
    x[i] = x[i + 1] + 1

main()
