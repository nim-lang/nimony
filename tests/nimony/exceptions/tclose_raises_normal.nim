# Errors of `.raises` coroutine iterators that are not being closed travel as
# before: out of a `finally` reached by running to the end, out of the body
# while a loop drives it, and an error of the loop body passes an iterator
# whose closing `finally` raises nothing.
{.feature: "canraise".}
import std/syncio
type A = ref object of Exception

iterator fin(tag: string): int {.closure, sideEffect, raises: ref Exception.} =
  try:
    yield 1
  finally:
    echo "  ", tag, " finally"
    raise A(msg: tag & " from finally")

iterator finP(): int {.passive, sideEffect, raises: ref Exception.} =
  try:
    yield 1
  finally:
    echo "  passive finally"
    raise A(msg: "passive from finally")

iterator body(): int {.closure, sideEffect, raises: ref Exception.} =
  try:
    yield 1
    raise A(msg: "from the body")
  finally:
    echo "  body finally"

iterator codes(): int {.closure, sideEffect, raises.} =
  yield 1
  raise ValueError

iterator quiet(): int {.closure, sideEffect, raises: ref Exception.} =
  try:
    yield 1
    yield 2
  finally:
    echo "  quiet finally"

proc main() =
  try:
    for x in fin("direct"): echo x
  except A as e: echo "caught ", e.msg
  except: echo "other"
  try:
    let v = fin
    for x in v("value"): echo x
  except A as e: echo "caught ", e.msg
  except: echo "other"
  try:
    for x in finP(): echo x
  except A as e: echo "caught ", e.msg
  except: echo "other"
  try:
    for x in body(): echo x
  except A as e: echo "caught ", e.msg
  except: echo "other"
  try:
    for x in codes(): echo x
  except ErrorCode as e: echo "caught code ", e
  try:
    for x in quiet():
      echo x
      raise A(msg: "from the loop body")
  except A as e: echo "caught ", e.msg
  except: echo "other"
main()
