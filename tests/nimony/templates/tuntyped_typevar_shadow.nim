# A typevar of a routine an `{.untyped.}` template declares shadows an outer
# symbol of the same name, as it does outside a template.
import std/syncio

type T = float
template declareT(name: untyped) {.untyped.} =
  func name[T](x: T): T = x
declareT(f)
echo f[int](3)
