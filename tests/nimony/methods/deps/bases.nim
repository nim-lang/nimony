
import std/syncio

type
  CustomBase* {.inheritable.} = object

func `=wasMoved`(x: var CustomBase) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
method `=destroy`(b: CustomBase) = discard
method `=trace`(b: var CustomBase; p: pointer) = discard

method reportIdentity*(b: CustomBase) {.sideEffect.} =
  echo "CustomBase"

# A method value is one routine program-wide, whichever module takes it.
type
  VB* = ref object of RootObj
  VD* = ref object of VB
method vm*(b: VB): int {.base.} = 30
method vm*(b: VD): int = 40
var va*: proc (b: VB): int {.nimcall.} = vm
