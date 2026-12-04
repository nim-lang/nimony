
import std/syncio

type
  CustomBase* {.inheritable.} = object

func `=wasMoved`(x: var CustomBase) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
method `=destroy`(b: CustomBase) = discard
method `=trace`(b: var CustomBase; p: pointer) = discard

method reportIdentity*(b: CustomBase) {.sideEffect.} =
  echo "CustomBase"
