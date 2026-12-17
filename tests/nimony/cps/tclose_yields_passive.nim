# A loop over a `.passive` iterator is left early: closing the iterator runs
# its `finally`, which yields. Nothing resumes the iterator again, so the
# program ends, reporting it; the code after that `yield` does not run.
# The report goes to stderr, unbuffered: it comes before the buffered stdout.
import std/syncio
iterator it(): int {.passive, sideEffect.} =
  try:
    yield 1
    yield 2
  finally:
    echo "finally"
    yield 3
    echo "after the yield in finally"
proc main =
  for x in it():
    echo x
    break
  echo "end"
main()
