# A `pure` root object has no type header, so a compile-time `sizeof` counts
# none, neither for the root nor for the types that inherit from it.
import std/syncio
type
  Root {.inheritable, pure.} = object
    b: int64
  Sub = object of Root
    z: int64
  Empty {.inheritable, pure.} = object
  SubEmpty = object of Empty
    z: int32
  Holder = object
    s: SubEmpty
    r: int32
  WithHeader {.inheritable.} = object
    p: pointer
const
  R = sizeof(Root)
  S = sizeof(Sub)
  E = sizeof(SubEmpty)
  H = sizeof(Holder)
  W = sizeof(WithHeader)
echo R, " ", sizeof(Root)
echo S, " ", sizeof(Sub)
echo E, " ", sizeof(SubEmpty)
echo H, " ", sizeof(Holder)
echo W == 2 * sizeof(pointer), " ", sizeof(WithHeader) == 2 * sizeof(pointer)
