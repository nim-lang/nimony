# While an iterator is being closed, its `finally` raises, its own outer `except`
# catches the error, and the code there yields. Nobody is there to take the
# value: the iterator returns from that `yield` too.
{.feature: "canraise".}
import std/syncio
type A = ref object of Exception

iterator c(): int {.closure, sideEffect, raises: ref Exception.} =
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
    echo "after the yield"

iterator p(): int {.passive, sideEffect, raises: ref Exception.} =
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
    echo "after the yield"

proc main =
  try:
    for x in c():
      echo x
      break
    echo "c left"
    for x in p():
      echo x
      break
    echo "p left"
  except: echo "caught outside"
main()
