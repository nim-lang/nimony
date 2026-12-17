# While the iterator is being closed, its `finally` raises, its own outer
# `except` catches the error, and the code there yields: that ends the
# program too, for a `.passive` iterator as for a `.closure` one.
# The report goes to stderr, unbuffered: it comes before the buffered stdout.
{.feature: "canraise".}
import std/syncio
type A = ref object of Exception
iterator it(): int {.passive, sideEffect, raises: ref Exception.} =
  try:
    try:
      yield 1
      yield 2
    finally:
      echo "finally"
      raise A(msg: "from finally")
  except A as e:
    echo "caught ", e.msg
    yield 3
proc main =
  try:
    for x in it():
      echo x
      break
    echo "after break"
  except: echo "caught outside"
main()
