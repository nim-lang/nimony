# A type named by a backquoted identifier in an `{.untyped.}` template body
# stays unresolved until the template expands.
import std/syncio

template declare(n: untyped) {.untyped.} =
  type `n _ T` = object
    x: int
  proc `make n`(): `n _ T` = `n _ T`(x: 1)

declare(foo)
echo makefoo().x

# A `(ref E)(...)` constructor in an `{.untyped.}` template or generic (llms#264).
type E = object
  x: int

template mk(v: int): untyped {.untyped.} = (ref E)(x: v)
proc mkg[T](v: T): ref E {.untyped.} = (ref E)(x: v)
echo mk(3).x
echo mkg(4).x
