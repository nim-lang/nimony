# A closure in a `.passive` iterator captures a heap string local and a heap
# string parameter: the environment and both strings are freed when the loop
# finishes and when it breaks.
import std/syncio

iterator pi(s: string): string {.passive, sideEffect.} =
  var acc = s & " local"
  let f = proc (x: string): string {.closure.} = x & acc & s
  yield f("one ")
  acc = s & " reassigned"
  yield f("two ")

proc main =
  let s = "a heap string, not inline " & $1
  for x in pi(s): echo x
  for x in pi(s):
    echo x
    break
main()
