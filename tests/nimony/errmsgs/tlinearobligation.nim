## `{.linearObligation(x, i).}`: from there on, `x` is written only
## element-wise, at `x[i ± const]` with one offset, through built-in indexing
## or a `.linear` accessor; once written, no other element of it is read.
import std / syncio

proc bump(x: var int) = inc x

proc main =
  var q = @[1, 2, 3, 4]
  var a = [1, 2, 3, 4]
  var s = "abcdefghijklmnopqrstuvwxyz"
  var t = 0
  let i = 1
  q.add 5       # before the obligation
  {.linearObligation(q, i).}
  {.linearObligation(a, i).}
  {.linearObligation(s, i, "is the test's output").}
  {.linearObligation(t, i).}
  q[i] = 4      # `seq`'s `[]=` is `.linear`
  inc q[i]      # so is its `var T` `[]`
  bump q[i]
  q[i] += q[i]  # the written element may be read
  a[i+1] = 4    # built-in indexing
  inc a[1+i]
  q.add 5
  q[0] = 1
  a[i] = 0
  s[i] = 'z'    # a `string`'s `[]=` is not `.linear`
  echo q[i+1], s.len
  t = 1
  echo q[i], a[1+i], s, t

main()
