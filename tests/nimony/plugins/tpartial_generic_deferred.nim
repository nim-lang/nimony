import std/[syncio, options]
template Partial[T](t: typedesc[T]): typedesc {.plugin: "deps/mpartial".}
type User = object
  name: string
  age: int
proc merge[T](x: T; p: Partial(T)): T =
  result = x
var u = User(name: "a", age: 1)
var patch: Partial(User)
patch.age = some(2)
echo merge(u, patch).age
