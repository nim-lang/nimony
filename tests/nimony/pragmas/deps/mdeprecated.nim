type
  OldObj* {.deprecated: "use NewObj".} = object
    x*: int
  OldInt* {.deprecated: "use int".} = int

const OldConst* {.deprecated.} = 3

proc foo1*(): int {.deprecated: "Use foo2 instead".} = 1
proc foo2*(): int = foo1() + 1 # this module's own use, reported as such

template oldTemplate*(): int {.deprecated.} = 5
template usesOld*(): int = foo1()
  # an expansion is not the fault of the module that expands it

proc oldGeneric*[T](x: T): T {.deprecated.} = x
