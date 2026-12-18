type
  F = object
    h: int

proc `=destroy`(x: F) {.raises.} =
  if x.h < 0: raise Failure

proc `=wasMoved`(x: var F) = x.h = 0

proc `=copy`(dest: var F; src: F) {.raises.} =
  if src.h < 0: raise Failure
  dest.h = src.h
