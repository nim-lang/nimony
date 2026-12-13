import std/syncio

# A deferred type plugin must be accepted by the object constraint while U is generic, then resolve to Point at instantiation.
template deferredObject[U](T: typedesc[U]): typedesc {.plugin: "deps/mdeferredobject".}

type
  Point = object
    x: int
  Box[T: object] = object
    value: T
  DeferredBox[T] = object
    value: Box[deferredObject(T)]

var box: DeferredBox[Point]
box.value.value.x = 42
echo box.value.value.x
