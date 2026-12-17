# The same for a `.passive` iterator, and for a raised `ErrorCode`: an error
# that escapes the iterator while it is being closed ends the program.
# The report goes to stderr, unbuffered: it comes before the buffered stdout.
{.feature: "canraise".}
import std/syncio
iterator p1(): int {.passive, sideEffect, raises.} =
  try:
    yield 1
    yield 2
  finally:
    echo "p1 finally"
    raise ValueError

proc main() =
  try:
    for x in p1():
      echo x
      break
    echo "after break"
  except: echo "caught"
main()
