# The start value of a loop variable must survive when its first use is the count
# of a variable shift: the native backend dropped the store of it.
import std/syncio

proc show(x: int) {.noinline.} = echo x

proc log2(n: int) {.noinline.} =
  show n
  var s = 0
  while (1 shl s) < n: inc s
  show s

proc fromThree(n: int) {.noinline.} =
  show n
  var s = 3
  while (n shr s) > 1: inc s
  show s

log2 4
log2 256
fromThree 16
fromThree 4096
