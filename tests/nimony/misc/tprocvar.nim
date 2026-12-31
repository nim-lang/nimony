import std / syncio

type
  Callback = proc (a, b: int)
  Reader = proc (xs: openArray[int]): int {.nimcall.}

proc first(xs: openArray[int]): int = xs[0]

proc theProc(a, b: int) =
  echo a, " ", b

proc main =
  var c: Callback = theProc
  c(1, 3)
  let read: Reader = first
  echo read([42])

main()
