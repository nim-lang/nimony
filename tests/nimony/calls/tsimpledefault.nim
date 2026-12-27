
import std / [syncio]

proc myecho(x: int = 4) =
  echo x

myecho()

# a default that calls a proc literal: the call site checks the typed
# `(expr (stmts (proc ...)) anonproc)` callee again
func addLit(a: int; w = (proc (): int = 3)()): int = a + w
echo addLit(1)

# the callee is not a routine symbol: a proc-typed field, called at top level
type Holder = object
  cb: proc (x: int = 3): int {.nimcall.}
proc inc1(x: int = 3): int = x + 1
let h = Holder(cb: inc1)
echo h.cb()
