# issue #3482: a `var T` result reached through a `ptr` is not checked against
# the first parameter: the compiler cannot enforce the rule through a pointer
# deref. Not officially supported (spec, "Var return type"), but accepted.
{.feature: "assumeSync".}
import std/syncio

type P = object
  items: seq[int]

var store = P(items: @[1, 2, 3])

proc item(key: string; i: int): var int =
  let p = addr store
  result = p.items[i]

var key = "x"
item(key, 1) = 5
echo store.items[1]
