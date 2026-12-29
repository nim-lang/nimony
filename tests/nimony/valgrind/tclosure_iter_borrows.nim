# A loop that names a `.closure` iterator may pass it `var` and `openArray`
# arguments, whether the iterator captures or not: the loop closes it while they
# are alive, so its `finally` can use them.
import std/syncio

iterator it(a: openArray[string]; b: var int): string {.closure, sideEffect.} =
  try:
    for x in a:
      inc b
      yield x
  finally: echo "  finally ", a.len, " ", b

proc main =
  let words = @["a long heap string, not inline " & $1, "a long heap string, not inline " & $2]
  var n = 0
  for x in it(words, n): echo x
  for x in it(words, n):
    echo x
    break
  echo n
  let tag = "captured, a long heap string " & $3
  iterator nested(a: openArray[string]; b: var int): string {.closure, sideEffect.} =
    try:
      for x in a:
        inc b
        yield x & tag
    finally: echo "  finally ", a.len, " ", b
  for x in nested(words, n):
    echo x
    break
  echo n
  # a temporary argument outlives the loop's way out as well
  for x in it([words[0] & " in a temporary"], n):
    echo x
    break
main()
