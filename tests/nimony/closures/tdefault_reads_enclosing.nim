import std/syncio

proc outer(n: int) =
  var m = 3
  let f = func (x = n; y = m): int = x * 10 + y
  m = 4
  echo f()
  echo f(5)
  # a default that is a capturing closure
  proc g(cb: proc (): int {.closure.} = (proc (): int {.closure.} = n)): int = cb()
  echo g()

outer(2)

# a closure literal whose default reads a captured local, and a sibling that
# mentions it: the literal becomes a field of the env (nimony-bugs-llms#461)
proc literalDefault() =
  var own = 1
  let f = proc (y = own): int {.closure.} = y
  let g = proc (): int {.closure.} = f()
  echo g()
  let h = proc (y = own): int = y # nimcall form
  let k = proc (): int {.closure.} = own + h(2)
  echo k()

literalDefault()
