# A jump out of a `try` in a pragma block, to a place that suspends.
{.feature: "canraise".}
import std/syncio
proc idle(x: int): int {.passive, sideEffect.} = x + 1
proc handler(k: int) {.passive, sideEffect.} =
  {.keepOverflowFlag.}:
    try:
      if k == 0: raise ValueError
      echo "body"
    except: echo "handler ", idle(4)
  echo "after"
proc final(k: int) {.passive, sideEffect.} =
  {.keepOverflowFlag.}:
    try:
      if k == 0: return
      echo "body"
    finally: echo "finally ", idle(4)
  echo "after"
handler(0)
handler(1)
final(0)
final(1)
