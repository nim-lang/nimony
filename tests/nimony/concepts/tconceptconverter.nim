## A concept operation is available through an implicit converter, just as it
## is at a normal call site.

import std/assertions

type
  HasValue = concept
    proc value(x: Self): int

  Source = object
    data: int

  Target = object
    data: int

converter toSource(x: Target): Source = Source(data: x.data)

proc value(x: Source): int = x.data

assert Target is HasValue
assert not (int is HasValue)
assert value(Target(data: 17)) == 17
