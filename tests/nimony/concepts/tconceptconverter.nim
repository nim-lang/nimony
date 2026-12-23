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

func value(x: Source): int = x.data

assert Target is HasValue
assert not (int is HasValue)
assert value(Target(data: 17)) == 17

# A converter applies once, at the argument: inside the matching of another
# converter's input it is not available, so conversions never chain.
type Wrapper = object
  v: int

converter toWrapper[T: HasValue](x: T): Wrapper = Wrapper(v: value(x))

proc takesWrapper(w: Wrapper): int = w.v

assert takesWrapper(Source(data: 4)) == 4
assert not compiles(takesWrapper(Target(data: 5)))

# a generic candidate reached through a converter
type
  Sized = concept
    proc size(x: Self): int
  Bag[T] = object
    items: seq[T]
  Single = object
    item: int

converter toBag(x: Single): Bag[int] = Bag[int](items: @[x.item])
proc size[T](b: Bag[T]): int = b.items.len

assert Single is Sized
assert size(Single(item: 3)) == 1

# a `var` parameter needs a location: a converter's value result is none,
# its `var T` result is one
type
  Resettable = concept
    proc reset(x: var Self)
  Counter = object
    n: int
  Snapshot = object
    n: int
  Holder = object
    c: Counter

converter toCounter(s: Snapshot): Counter = Counter(n: s.n)
converter counterOf(h: var Holder): var Counter = h.c
proc reset(x: var Counter) = x.n = 0

assert not (Snapshot is Resettable)
assert Holder is Resettable
