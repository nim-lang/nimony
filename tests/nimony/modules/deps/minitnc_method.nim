# Because Solid has a method, nimsem doesn't record its generated `=wasMoved`.
# It must still keep the init proc: that hook sets the RTTI field of `solid`.
type
  Solid {.inheritable.} = object
    faces: int
method volume(s: Solid): int {.base.} = s.faces
var solid: Solid
proc methodHook*(): int =
  {.cast(assumeSync).}:
    result = solid.faces + volume(solid)
    if solid of Solid: inc result
