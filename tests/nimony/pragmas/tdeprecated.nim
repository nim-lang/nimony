# Issue #3514: the use of a `.deprecated` symbol is a warning.
import deps/mdeprecated
export foo1 # passes the symbol on: no use

func local1(): int
  {.deprecated: "Use local2 instead".} =
  return 1

discard local1()
discard foo1()
discard foo2()
discard oldTemplate()
discard usesOld()
discard oldGeneric(1)
discard oldGeneric("a")

var a: OldObj
discard a.x
var b: OldInt = OldConst
discard b

# constant evaluation replaces these uses
const folded = OldConst + 1
const evaluated = foo1()
when OldConst == 3:
  discard folded + evaluated

proc generic[T](x: T): T =
  discard foo1() # reported once, not per instance
  result = x
discard generic(1)
discard generic("a")

proc old(): int {.deprecated.} =
  foo1() # deprecated code may use deprecated code

when compiles(foo1()):
  discard

# switches
{.push warning[Deprecated]: off.}
discard foo1()
discard oldTemplate()
{.push warning[Deprecated]: on.}
discard foo1() # reported
{.pop.}
var c: OldInt = 1
discard c
{.pop.}
discard foo1() # reported

proc p() =
  {.push warning[Deprecated]: off.}
  discard foo1()
  {.pop.}
  discard foo1() # reported
p()

{.warning[Deprecated]: off.} # for the rest of the file
{.warning[UnusedImport]: off.} # Nim's: ignored
discard old()

# `cursor` is a pragma and a declaration's tag
type Node = ref object
  next: nil Node
proc withCursor(n: Node) =
  var it {.cursor.} = n
  discard it
withCursor(Node(next: nil))
