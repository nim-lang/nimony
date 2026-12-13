# A type named by a backquoted identifier in an `{.untyped.}` template body
# stays unresolved until the template expands.
import std/syncio

template declare(n: untyped) {.untyped.} =
  type `n _ T` = object
    x: int
  proc `make n`(): `n _ T` = `n _ T`(x: 1)

declare(foo)
echo makefoo().x
