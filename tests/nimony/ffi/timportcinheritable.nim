import std/syncio
type
  Base {.importc: "Base_t", inheritable.} = object
    a: cint
proc take(x: Base) = discard
var b: Base
take b
echo "ok"
