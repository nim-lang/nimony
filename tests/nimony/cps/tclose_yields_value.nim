# An iterator value is dropped after the loop that last resumed it is gone:
# closing it runs a `finally` that yields. The value would go to the dead
# loop's variable: the program ends, reporting the yield, instead.
# The report goes to stderr, unbuffered: it comes before the buffered stdout.
import std/syncio
iterator it(): string {.closure, sideEffect.} =
  try:
    yield "first"
    yield "second"
  finally:
    echo "finally"
    yield "from finally"
proc loopOnce(v: iterator(): string {.closure.}) =
  for x in v():
    echo x
    break
proc main =
  block:
    let v = it
    loopOnce(v)
    echo "dropping"
  echo "end"
main()
