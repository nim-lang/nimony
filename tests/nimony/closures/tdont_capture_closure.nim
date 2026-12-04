import std/assertions

# issue #2115

proc takesClosure(clsr: proc () {.closure.}) =
  clsr()

proc testClosureWOEnv =
  func closureWOEnv() {.closure.} = discard

  closureWOEnv()
  takesClosure(closureWOEnv)

testClosureWOEnv()

proc takesClosureInt(clsr: proc (x: int): int {.closure.}) =
  assert clsr(123) == 234

proc testClosureWOEnvInt =
  func closureWOEnvInt(x: int): int {.closure.} = x + 111

  takesClosureInt(closureWOEnvInt)

testClosureWOEnvInt()

proc testClosureWOEnvInt2 =
  var a = 111
  func closureProcInt(x: int): int {.closure.} = x + a
  func closureWOEnvInt(x: int): int {.closure.} = x + 111

  takesClosureInt(closureProcInt)
  takesClosureInt(closureWOEnvInt)

testClosureWOEnvInt2()
