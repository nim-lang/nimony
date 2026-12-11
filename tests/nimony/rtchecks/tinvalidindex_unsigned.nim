
import std / [syncio]

type
  TA = array['a'..'c', int]

proc main(a: TA) =
  for c in 'a'..'d':
    echo a[c]
    flushFile(stdout)

main([1, 2, 3])
