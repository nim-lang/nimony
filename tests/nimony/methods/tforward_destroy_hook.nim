import std/syncio
# a forward-declared `=destroy` of an inheritable type dispatches like one without
type
  Base = object of RootObj
    x: int
  D = object of Base
    y: int
func `=wasMoved`(x: var Base) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
func `=wasMoved`(x: var D) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
proc `=destroy`(x: Base) {.sideEffect.}
proc `=destroy`(x: D) {.sideEffect.}
proc `=destroy`(x: Base) {.sideEffect.} = echo "destroy base ", x.x
proc `=destroy`(x: D) {.sideEffect.} = echo "destroy d ", x.y
proc main =
  let r = (ref D)(y: 7)
  let b: ref Base = r
  echo b.x
  let d {.used.} = D(y: 3)
main()
