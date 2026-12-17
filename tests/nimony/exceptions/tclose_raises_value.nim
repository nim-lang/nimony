# An iterator value is dropped after the loop that last resumed it is gone:
# closing it runs its `finally`, which raises. The program ends, reporting the
# error; it does not land in the dead loop's result slot.
# The report goes to stderr, unbuffered: it comes before the buffered stdout.
{.feature: "canraise".}
import std/syncio
type A = ref object of Exception
iterator r1(): int {.closure, sideEffect, raises: ref Exception.} =
  try:
    yield 1
    yield 2
  finally:
    echo "r1 finally"
    raise A(msg: "from finally")

proc loopOnce(v: iterator(): int {.closure, raises: ref Exception.}) {.raises: ref Exception.} =
  for x in v():
    echo x
    break

proc main() {.raises: ref Exception.} =
  block:
    let v = r1
    loopOnce(v)
    echo "dropping"
  echo "end"
try: main()
except: echo "caught at top"
