import std/assertions

template typedTempl() =
  func injectedProc() {.inject.} = discard
  func gensymProc() {.gensym.} = discard
  let injectedLocal {.inject.} = 123
  let gensymLocal {.gensym.} = 456
  type InjectedType {.inject.} = object
    field: int
  type GensymType {.gensym.} = object
    field: int
  type Enum {.inject.} = enum e1, e2

typedTempl()

injectedProc()
assert injectedLocal == 123
let obj = InjectedType(field: 456)
let efld: Enum = e1

# A toplevel template injects the type after the first signature pass (#3419)
proc shifted(p: InjectedType = InjectedType(field: 1)): InjectedType =
  InjectedType(field: p.field + 1)

assert shifted(obj).field == 457
assert shifted().field == 2

# A call before the definition also needs the resolved signature
assert defaultField() == 9
proc defaultField(p = InjectedType(field: 9)): int = p.field

proc shiftedFirst(items: varargs[InjectedType]): int =
  offset(@[(items[0], 2)]).field
proc offset[T](items: seq[(InjectedType, T)]): InjectedType =
  InjectedType(field: items[0][0].field + int(items[0][1]))

assert shiftedFirst(obj) == 458

proc readField(h: Holder): int = h.p.field
type
  Alias = InjectedType
  Base = object of RootObj
    p: Alias = Alias(field: 3)
  Holder = object of Base

assert readField(Holder()) == 3

assert not declared(gensymProc)
assert not declared(gensymLocal)
assert not declared(GensymType)

# issue #1597

template valueTempl(): int {.untyped.} =
  var x {.inject.} = 1
  x + 1

func valueProc*(): int =
  valueTempl() # Error: attempt to redeclare: x

assert valueProc() == 2

# Exports belong to the module that expands the template (#3420)
template declarePublic() =
  proc exportedGensym*(): int = 42
  type PublicPoint* {.inject.} = object
    x*: int
  proc publicOrigin*(): PublicPoint {.inject.} = PublicPoint(x: 0)
  const publicAnswer* {.inject.} = 42

declarePublic()
assert publicOrigin().x == 0
assert publicAnswer == 42

template declareLater*() =
  proc hiddenUntilExpansion*(): int = 19
  proc later*(): int {.inject.} = 17

assert not compiles(block:
  declareLater()
)
