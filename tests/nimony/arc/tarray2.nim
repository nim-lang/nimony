
import std / syncio

type
  Obj = object
    x, y: int

func `=wasMoved`(x: var Obj) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
proc `=destroy`(o: Obj) {.sideEffect.} = echo "destroy"

func main =
  var x {.used.} = [Obj(x: 1, y: 2), Obj(x: 3, y: 4)]

main()
