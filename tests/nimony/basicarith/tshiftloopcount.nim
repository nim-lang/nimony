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

# The same for a store followed by a copy, `state = 3; last = state`, when more reads
# the variable than the copy: an earlier statement of the loop, in the next round ...
proc nextRound(n: int): int {.noinline.} =
  var state = 1
  var last = 0
  result = 0
  for i in 0 ..< n:
    result += state
    state = 3
    last = state
  result = result * 10 + last

proc inCondition(n: int; o: var int): int {.noinline.} =
  var step = 1
  result = 0
  while result < n:
    result = result + step
    step = 10
    o = step

echo nextRound(3)
var copied = 0
echo inCondition(25, copied), " ", copied

# ... a statement after a call that does not return ...
proc die(x: int) {.noinline, noreturn.} = quit x
proc afterDie(n: int; o: var char): int {.noinline.} =
  var c = chr(n and 127)
  c = '\3'
  o = c
  if n > 90: die(5)
  result = ord(c) * 10 + n

var ch = 'a'
echo afterDie(1, ch), " ", ord(ch)

# ... or the copy's own destination
proc fill(a: ptr UncheckedArray[int]) {.noinline.} =
  var s = 3
  a[s] = s
proc fillNext(a: ptr UncheckedArray[int]) {.noinline.} =
  var s = 3
  a[s + 1] = s

var arr = [0, 0, 0, 0, 0]
fill(cast[ptr UncheckedArray[int]](addr arr))
echo arr[0], arr[1], arr[2], arr[3], arr[4]
fillNext(cast[ptr UncheckedArray[int]](addr arr))
echo arr[0], arr[1], arr[2], arr[3], arr[4]
