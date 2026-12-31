import std/syncio

# llms#1085: the environment of a closure created in a `.nodestroy` proc
proc counter(): int {.nodestroy.} =
  var k = 2
  let bump = proc () {.closure.} = k = k + 5
  bump()
  bump()
  result = k

echo counter()
