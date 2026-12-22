# A loop over a `.closure` iterator is left early: closing the iterator runs
# its `finally`, which raises. No one can take that error (closing is a
# destructor's job), so the program ends, reporting it; the `except` around
# the loop never sees it.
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

proc main() =
  try:
    for x in r1():
      echo x
      break
    echo "after break"
  except A as e: echo "caught ", e.msg
  except: echo "other"
main()
