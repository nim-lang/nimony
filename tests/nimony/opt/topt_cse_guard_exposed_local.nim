# A contract that held for a local is checked again after a store through a
# pointer that a call returned: the pointer can name the local.

var current {.threadvar.}: nil ptr int

proc activate(p: ptr int) {.noinline.} = current = p
proc active(): ptr int {.noinline.} = cast[ptr int](current)

proc get(x: int): int {.requires: (x > 0), inline.} = x

proc checkedAgain(start: int): int {.noinline.} =
  var x = start
  activate addr x
  let p = active()       # `p` is `addr x`
  result = get(x)
  p[] = 0
  result += get(x)       # the contract fails: `x` is 0 now

discard checkedAgain(3)
