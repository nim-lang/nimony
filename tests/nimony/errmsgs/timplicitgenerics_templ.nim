{.feature: "implicitGenerics".}
import std/syncio
# A type class a template expands to is not the one it names inside: `TC` is
# `SomeFloat` here, a type of its own, so `b` stays an integer.
template TC: untyped =
  when int is SomeInteger: SomeFloat else: SomeInteger
proc f(a: TC; b: SomeInteger) = echo "f ", sizeof(a), " ", sizeof(b)
f(1.0, 2.0)
