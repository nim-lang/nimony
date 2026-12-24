# A `var` parameter passed on to a method that takes a `var` is a pointer to
# the object: the type header is read through it
import std/syncio
type
  B {.inheritable.} = object
    id: int
  D = object of B
method who(x: var B) {.base.} =
  echo "B ", x.id
  inc x.id
method who(x: var D) =
  echo "D ", x.id
  inc x.id
proc callB(x: var B) = who x
proc callD(x: var D) = who x
proc methods =
  var b = B(id: 1)
  var d = D(id: 5)
  callB b
  callB d
  callD d
  echo b.id, " ", d.id
methods()
