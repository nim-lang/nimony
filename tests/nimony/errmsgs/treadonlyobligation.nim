## `{.readonlyObligation.}`: no mutation of the variable from there on.
import std / syncio

proc bump(x: var int) = inc x

proc main =
  var a = [1, 2, 3]
  var s = @[1, 2]
  var t = 0
  a[0] = 5 # before the obligation
  {.readonlyObligation: a.}
  {.readonlyObligation(s, "is borrowed by the test").}
  a[1] = 4
  inc a[2]
  bump a[0]
  s.add 1
  t = a[0] + s[0] # reads are fine, `t` is not under an obligation
  proc inner() = a[0] = 9
  inner()
  echo t

main()
