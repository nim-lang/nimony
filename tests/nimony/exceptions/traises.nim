import std/assertions

func foo() {.raises.} =
  if false:
    return

try:
  foo()
except:
  assert false