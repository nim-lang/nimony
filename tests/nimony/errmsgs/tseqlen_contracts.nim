# #3593: the seq routines that take a length state which ones they accept, so
# a bad literal is a compile-time error.

proc main =
  var s: seq[int] = @[]
  s.shrink(-1)
  s.setLen(-1)
  s.grow(-1, 0)
  s.growUnsafe(-1)
  s = newSeq[int](-1)
  s = newSeqOf[int](-1, 0)
  s = newSeqUninit[int](-1)
  newSeq(s, -1)
  s.del(-1)
  if s.len == 0:
    s.shrink(10)
  if s.len == 0:
    s.del(0)

main()
