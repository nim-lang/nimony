## nimony#3308: `inc` writes its operand like an assignment does, so the
## output index rule applies to it.
import std / [parfor, syncio]

proc main =
  const N = 2_000_000
  var hist: array[4, int] = [0, 0, 0, 0]
  for i in 0 || (N-1):
    inc hist[i and 3]
  echo hist[0] + hist[1] + hist[2] + hist[3], " want ", N

main()
