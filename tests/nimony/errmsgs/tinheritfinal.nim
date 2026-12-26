# issue #2728
type
  F {.final.} = object of RootObj
  G = object of F

# the object of `ref Other[T]` has its own declaration for the pragma
type
  Other[T] = object
  RefOther[T] {.acyclic.} = ref Other[T]
