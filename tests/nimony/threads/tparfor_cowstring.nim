## nimony#3309: a string output that shares its buffer with another string
## is made unique once, before the chunks run, not by each chunk's first store.
import std / [parfor, syncio]

proc main =
  const N = 400_000
  var s = newString(N)
  for k in 0 ..< N: s[k] = 'a'
  let keep = s                 # shares the buffer
  for i in 0 || (N-1):
    s[i] = 'z'
  var z = 0
  var leaked = 0
  for k in 0 ..< N:
    if s[k] == 'z': inc z
    if keep[k] == 'z': inc leaked
  echo "s has ", z, " of ", N, "; keep (never written) has ", leaked, " 'z'"

main()
