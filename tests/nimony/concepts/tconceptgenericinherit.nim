import std/assertions

## Generic concepts may inherit from other generic concepts via `(at Parent T)`.

type
  Foo*[T] = concept
    func foo(x: Self): T

  Bar*[T] = concept of Foo[T]
    func bar(x: Self): T

func foo*(x: int): int = x
func bar*(x: int): int = x

when int is Bar:
  type CheckIntSatisfiesBar = int
else:
  {.error: "int must satisfy Bar including inherited Foo requirements".}

proc useBar*[T: Bar](x: T): T =
  discard x.foo()
  discard x.bar()
  x

assert useBar(3) == 3

## A generic concept with several parents is checked again when instantiated.

type
  HasA = concept
    func a(x: Self): int
  HasB = concept
    func b(x: Self): int
  Both[T] = concept of HasA, HasB
    func both(x: Self): T

func a(x: int): int = x
func b(x: int): int = x + 1
func both(x: int): int = x + 2

proc useBoth[X: Both[int]](x: X): int = x.a + x.b + x.both

assert useBoth(3) == 12
