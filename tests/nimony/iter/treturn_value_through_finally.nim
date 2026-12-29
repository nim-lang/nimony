# `return x` in a `for` loop whose iterator brings a `finally`: `x` is read
# before the locals of the loop are destroyed and before the `finally` runs.
{.feature: "canraise".}
import std/syncio

type Res = object
  s: string
proc `=destroy`(r: Res) =
  if r.s.len > 0: echo "  close ", r.s
  `=destroy`(r.s)
proc `=wasMoved`(r: var Res) = `=wasMoved`(r.s)
proc `=copy`(dest: var Res; src: Res) {.error.}
proc open(s: string): Res = Res(s: s)

iterator withFinally(n: int): int {.sideEffect.} =
  try:
    var it {.used.} = open("iterator local")
    for i in 0..<n: yield i
  finally: echo "  finally"
iterator withDefer(n: int): int {.sideEffect.} =
  defer: echo "  defer"
  for i in 0..<n: yield i
iterator closureIter(n: int): int {.closure.} =
  for i in 0..<n: yield i
iterator passiveIter(n: int): int {.passive, sideEffect.} =
  try:
    for i in 0..<n: yield i
  finally: echo "  passive finally"
iterator overwrites(x: var int): int =
  try: yield 1
  finally: x = 99

proc anInt(k: int): int =
  for x in withFinally(3):
    if x == k: return x * 10
  return -1
proc aBool(k: int): bool =
  for x in withDefer(3): return x == k
  return false
proc closureInt(k: int): int =
  for x in closureIter(3):
    if x == k: return x * 10
  return -1
proc passiveInt(k: int): int =
  for x in passiveIter(3):
    if x == k: return x * 10
  return -1
proc aString(k: int): string =
  for x in closureIter(3):
    for y in withFinally(2):
      let s = "v" & $x
      if x + y == k: return s & "!"
  return "none"
proc moved(k: int): Res =
  result = open("initial")
  for x in withFinally(3):
    var r = open("r" & $x)
    if x == k: return r
  return open("none")
proc location(a: var array[3, int]; k: int): var int =
  for x in withFinally(3):
    if x == k: return a[x]
  return a[0]
proc fail(x: int): int {.raises.} =
  if x == 1: raise ValueError
  result = x + 5
proc raising(k: int): int {.raises.} =
  for x in withDefer(3):
    if x == k: return fail(x)
  return -1
proc changedLater(): int =
  var c = 5
  for x in overwrites(c): return c * x
  return -1

let i1 = anInt(1)
echo i1
let b1 = aBool(0)
echo b1
let c1 = closureInt(2)
echo c1
let p1 = passiveInt(1)
echo p1
let s1 = aString(1)
echo s1
proc useMoved() =
  let r = moved(1)
  echo r.s
useMoved()
var arr = [1, 2, 3]
location(arr, 2) = 30
echo arr[2]
for k in [0, 1]:
  try:
    let r = raising(k)
    echo r
  except: echo "caught"
let l1 = changedLater()
echo l1
