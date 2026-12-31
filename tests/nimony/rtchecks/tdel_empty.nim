# `del` on an empty seq used to leave `s.len == -1`.

proc main(idx: int) =
  var s: seq[int] = @[]
  s.del(idx)

main(0)
