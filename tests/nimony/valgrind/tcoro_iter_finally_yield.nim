# A `yield` in a `finally` reached by running to the end hands its value out
# like any other, through an iterator value too; nothing leaks.
import std/syncio

proc made(tag: string): string =
  result = tag & " a long heap string, not inline"

iterator gen(): string {.closure, sideEffect.} =
  try:
    yield made("first")
    yield made("second")
  finally:
    echo "  finally"
    yield made("from finally")
    echo "  finally done"

iterator genP(): string {.passive, sideEffect.} =
  try:
    yield made("first")
    yield made("second")
  finally:
    echo "  finally"
    yield made("from finally")
    echo "  finally done"

proc main =
  echo "closure"
  for x in gen(): echo x
  echo "passive"
  for x in genP(): echo x
  echo "value"
  let v = gen
  for x in v(): echo x
  echo "end"
main()
