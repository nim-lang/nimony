## `{.linearObligation.}`: from there on, only element-wise writes, through
## built-in indexing or a `.linear` accessor.
import std / syncio

proc bump(x: var int) = inc x

proc main =
  var q = @[1, 2, 3]
  var a = [1, 2, 3]
  var s = "abcdefghijklmnopqrstuvwxyz"
  q.add 4       # before the obligation
  {.linearObligation: q.}
  {.linearObligation: a.}
  {.linearObligation(s, "is the test's output").}
  q[0] = 4      # `seq`'s `[]=` is `.linear`
  inc q[1]      # so is its `var T` `[]`
  bump q[2]
  q[0] += 1
  a[0] = 4      # built-in indexing
  inc a[1]
  q.add 5
  q = @[1]
  a = [0, 0, 0]
  s[0] = 'z'    # a `string`'s `[]=` is not `.linear`
  echo q[0], a[0], s

main()
