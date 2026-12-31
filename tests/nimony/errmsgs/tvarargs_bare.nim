proc a(x: int; y: varargs; z: int) = discard
proc b(x: varargs; y: cint): cint {.importc: "someCFunction".}
type P = proc (x: varargs; y: int)
