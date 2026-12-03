## nimony#3308: the element store `hist[k] = v` of a `seq` is a write of the
## output `hist` at `k`.
import std / [parfor, syncio]

proc main =
  const N = 2_000_000
  var hist = newSeq[int](4)
  for i in 0 || (N-1):
    hist[i and 3] = hist[i and 3] + 1
  echo hist[0]

main()
