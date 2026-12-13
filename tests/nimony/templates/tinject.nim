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

proc shifted(q: InjectedType): InjectedType =
  InjectedType(field: q.field + 1)

assert shifted(obj).field == 457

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

template declarePublic() =
  proc exportedGensym*(): int = 42
  type PublicPoint* {.inject.} = object
    x*: int
  proc publicOrigin*(): PublicPoint {.inject.} = PublicPoint(x: 0)
  const publicAnswer* {.inject.} = 42

declarePublic()
assert publicOrigin().x == 0
assert publicAnswer == 42

assert not compiles(block:
  declarePublic()
)

assert not compiles(block:
  proc localScope() =
    declarePublic()
)

# A generated name and a typed argument must survive the signature pass

template declareBox*(Name: untyped; T: typedesc): untyped {.untyped.} =
  type Name {.inject.} = object
    value: T

declareBox(IntBox, int)

proc boxed(value: int): IntBox = IntBox(value: value)
assert boxed(12).value == 12

template declareNestedBox() =
  declareBox(NestedBox, int)

declareNestedBox()

proc nestedBox(value: int): NestedBox = NestedBox(value: value)
assert nestedBox(34).value == 34

var declarationCount = 0

template declareWithValues(values: varargs[int]) =
  inc declarationCount
  type VarargsBox {.inject.} = object
    value: int
  for value in unpack():
    assert value > 0

declareWithValues(1, 2)

proc varargsBox(value: int): VarargsBox = VarargsBox(value: value)
assert varargsBox(78).value == 78
assert declarationCount == 1

# A generated routine retains the unused-local exemption after early expansion

template declareReader() =
  proc generatedReader(): int {.inject.} =
    let unusedValue = 1
    2

declareReader()
assert generatedReader() == 2


template declareGenericBox[T](Name: untyped) {.untyped.} =
  type Name {.inject.} = object
    value: T

declareGenericBox[int](GenericBox)
proc genericBox(value: int): GenericBox = GenericBox(value: value)
assert genericBox(91).value == 91
