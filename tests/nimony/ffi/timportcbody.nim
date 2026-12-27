# The body of an imported routine is not used: the foreign one is called.
import std/syncio

proc c_abs(x: cint): cint {.importc: "abs", header: "<stdlib.h>".} =
  ## The absolute value.

proc c_abs2(x: cint): cint {.importc: "abs", header: "<stdlib.h>".} =
  ## With an example.
  runnableExamples:
    doAssert c_abs2(-1) == 1

proc c_abs3(x: cint): cint {.importc: "abs", header: "<stdlib.h>".} =
  result = 7

proc checked(x: cint): cint {.importc: "abs", header: "<stdlib.h>", requires: x > -1000.} =
  ## With a contract.

echo c_abs(-3), " ", c_abs2(-4), " ", c_abs3(-5), " ", checked(-6)
