import std / [parfor, syncio]

proc main() =
  var x = newSeq[int](4)
  for i in 0 ||< x.len:
    proc value(j: int): int {.raises.} =
      if j == 0: raise Failure
      return j

    for j in 0 ..< 3:
      if j == 1: continue
      try:
        x[i] = value(j)
      except ErrorCode:
        discard
  echo x[3]

main()
