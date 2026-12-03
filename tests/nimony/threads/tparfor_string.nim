## nimony#3309: a `string`'s `[]=` is not `.linear` (its buffer is
## copy-on-write: the first store of a shared string copies it), so a string
## cannot be an output of a `||` loop.
import std / [parfor, syncio]

proc main =
  const N = 400_000
  var s = newString(N)
  let keep = s                 # shares the buffer
  for i in 0 || (N-1):
    s[i] = 'z'
  echo s.len, keep.len

main()
