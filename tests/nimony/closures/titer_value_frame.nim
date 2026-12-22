# An iterator value builds its frame before cps lays it out; its first call
# must find the parameters it re-delivers and its locals defaulted, here and
# under the native back end (which stores only the fields a constructor
# names).
import std/syncio

iterator it(s: string): int {.closure, sideEffect.} =
  var local = s & " and a local, not inline either"
  yield s.len
  yield local.len

proc main =
  let v = it
  for x in v("a long heap string, not inline " & $1):
    echo x
    break
  for x in v("other heap string, not inline " & $2): echo x
  let w = it
  for x in w("third heap string, not inline " & $3): echo x
main()
