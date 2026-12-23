import std/syncio

# planetis-m/nimony-bugs-llms#329: a pushed `importc` is for the procs of the
# section, not for the proc types of their parameters.
{.push importc, cdecl.}
proc atexit(fn: proc () {.cdecl.}): cint
{.pop.}

type Callback = proc (x: cint): cint {.cdecl.}
{.push importc.}
proc abs(x: cint): cint {.cdecl.}
proc unusedTakesCallback(cb: Callback): cint {.cdecl.}
{.pop.}

func onExit() {.cdecl.} = discard
echo atexit(onExit)
echo abs(-3)

# planetis-m/nimony-bugs-llms#369: a pushed calling convention does not reach
# a proc type, here a generic one instantiated inside the section (as in Nim 2).
type Cb[T] = proc (x: T): T
func twice(x: int32): int32 = x * 2'i32
{.push cdecl.}
proc use() {.nimcall.} =
  let c: Cb[int32] = twice
  echo c(4'i32)
{.pop.}
use()

# A pushed `exportc` (it names the declared symbol) does not.
{.push exportc.}
type Plain = proc (x: int32): int32
{.pop.}
func thrice(x: int32): int32 = x * 3'i32
let p: Plain = thrice
echo p(3'i32)
