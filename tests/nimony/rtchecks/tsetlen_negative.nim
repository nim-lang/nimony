# #3593: this used to leave `s.len == -1`.

proc main(newLen: int) =
  var s = @[1, 2, 3]
  s.setLen(newLen)

main(-1)
