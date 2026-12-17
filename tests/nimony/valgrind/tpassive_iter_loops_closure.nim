# A `.passive` iterator that loops over a `.closure` iterator with a heap
# parameter: the closure frame and its copy of the string are freed whether
# the loops finish, the outer loop breaks, or the inner loop runs in a
# `finally` while the passive iterator is being closed.
import std/syncio

iterator helper(s: string): string {.closure, sideEffect.} =
  yield s & " one"
  yield s & " two"

proc work(s: string): string {.passive.} = s & "!"

iterator yielding(s: string): string {.passive, sideEffect.} =
  for y in helper(s):
    yield work(y)
  yield s

iterator closing(s: string): string {.passive, sideEffect.} =
  try:
    yield s
  finally:
    for y in helper(s & " in finally"): echo y

proc main =
  let s = "a heap string, not inline " & $1
  for x in yielding(s): echo x
  for x in yielding(s):
    echo x
    break
  for x in closing(s):
    echo x
    break
  for x in closing(s): echo x
main()
