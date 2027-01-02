# An untyped body keeps a tuple unpacking as parsed: the written type follows
# the names, and a nested unpacking has no value.
import std/syncio

template typed(e: untyped) {.untyped.} =
  let (a, b): tuple[x: int, y: int] = e
  let (c, d): (int, int) = e
  echo a, b, c, d

proc generic[T](e: (T, T)) {.untyped.} =
  var (a, b): tuple[x: T, y: T] = e
  echo a, b

template nested(e: untyped) {.untyped.} =
  let (a, (b, c)) = e
  echo a, b, c

template nestedTyped(e: untyped) {.untyped.} =
  let (a, (b, c): tuple[x: int, y: string]) = e
  echo a, b, c

proc main() =
  typed((1, 2))
  generic((3, 4))
  nested((5, (6, "x")))
  nestedTyped((7, (8, "y")))
main()
