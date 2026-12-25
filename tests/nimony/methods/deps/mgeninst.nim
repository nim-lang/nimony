## Generic classes; `mgeninstmaker` and the tests instantiate them separately.
type
  Base*[T] = ref object of RootObj
    v*: T
  Derived*[T] = ref object of Base[T]
    w*: T

  VBase*[T] {.inheritable.} = object
    v*: T
  VDerived*[T] = object of VBase[T]
    w*: T

  Plain*[T] = ref object of RootObj
    v*: T

var gb*: VBase[int]

method aa*[T](x: Base[T]): string {.base.} = "base-aa"
method bb*[T](x: Base[T]): string {.base.} = "base-bb"
method cc*[T](x: Base[T]): string {.base.} = "base-cc"
method get*[T](x: Base[T]): T {.base.} = x.v
method put*[T](x: Base[T]; y: seq[T]): string {.base.} = "base-put"
method later*[T](x: Base[T]): int {.base, passive.} = 1

method aa*[T](x: Derived[T]): string = "derived-aa"
method bb*[T](x: Derived[T]): string = "derived-bb"
method cc*[T](x: Derived[T]): string = "derived-cc"
method get*[T](x: Derived[T]): T = x.w
method put*[T](x: Derived[T]; y: seq[T]): string = "derived-put"
method later*[T](x: Derived[T]): int {.passive.} = 2

# no instance for `Plain[string]`
method only*[T: SomeInteger](x: Plain[T]): string {.base.} = "only"
