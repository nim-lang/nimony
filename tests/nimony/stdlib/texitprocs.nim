import std/[exitprocs, assertions, syncio]

proc plain() =
  echo "plain"

proc noConv() {.noconv.} =
  echo "noconv"

proc registerCaptured() =
  var captured = 0
  let clos: proc () {.closure.} = proc () {.closure.} =
    captured = 42
    echo "closure ", captured
  addExitProc(clos)

assert getProgramResult() == 0

addExitProc(plain)
addExitProc(noConv)
registerCaptured()

setProgramResult(7)
assert getProgramResult() == 7

echo "main"
