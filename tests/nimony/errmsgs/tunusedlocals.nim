# An unused let/var/const local of a routine is an error; `{.used.}` and the
# name `_` exempt it. Any reference counts as a use, an assignment included.

template withTemp(body: untyped) =
  let tmp = 3   # template expansions are exempt
  body

proc simple(a: int): int =
  let unusedLet = a + 1
  var unusedVar = 3
  const unusedConst = 4
  let exempt {.used.} = 5
  var assigned = 0
  assigned = 2
  let (first, second) = (1, 2)
  let _ = 7
  withTemp:
    result = first

proc outer(): int =
  let captured = 4
  proc inner(): int {.closure.} = captured
  result = inner()

proc generic[T](x: T): T =
  let unusedInGeneric = x
  result = x

discard simple(3)
discard outer()
discard generic(1)
discard generic("a")

proc loops() =
  for i in 0 ..< 3: discard  # a loop variable may go unused, as in Nim

loops()

proc folded(): int =
  var w = 1
  result = sizeof(w)  # sem folds it to a constant; it still counts as a use

discard folded()
