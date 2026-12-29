# An `UncheckedArray` field takes no space but aligns the object like its
# element, at compile time as at run time.
import std/syncio
type
  Narrow = object
    n: int8
    tail: UncheckedArray[int8]
  Wide = object
    n: int8
    tail: UncheckedArray[int32]
const
  N = sizeof(Narrow)
  W = sizeof(Wide)
echo N, " ", sizeof(Narrow)
echo W, " ", sizeof(Wide)
