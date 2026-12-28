import std / [syncio, assertions]

func sort(a: var openArray[int]) =
  var n = a.len
  while true:
    var swapped = false
    var i = 0
    while i < n-1:
      if a[i] > a[i+1]:
        swap a[i], a[i+1]
        swapped = true
      inc i
    dec n
    if not swapped: break

var x = [3, 2, 1, 6, 7, 4, 5]
sort x

var i = 0
while i < x.len:
  echo x[i]
  inc i

# issue #1349
# tests if procs can assign a value to var openArray parameter element
func fill(a: var openArray[int], x: int) =
  for i in 0 ..< a.len:
    a[i] = x

block:
  var x = [1, 2, 3]
  fill(x, 4)
  for i in x:
    echo i

func foo(x: openArray[int]) =
  assert x.low == 0
  assert x.high == 2

foo([1, 2, 3])

func empty1(args: openArray[int]) =
  assert args.len == 0

empty1([])
empty1(@[])

func execProcess*(
    args: openArray[int] = []) =
  discard

execProcess()

func execProcess2*(
    args: openArray[int] = @[]) =
  discard

execProcess2()

proc emptyGeneric[T](a: T, args: openArray[T]) =
  assert args.len == 0

emptyGeneric("abc", [])
emptyGeneric("def", @[])

proc execProcessGeneric*[T](
    a: T,
    args: openArray[T] = []) =
  discard

execProcessGeneric("abc")

proc execProcessGeneric2*[T](
    a: T,
    args: openArray[T] = @[]) =
  discard

execProcessGeneric2("def")

proc testToSeq[T](x: openArray[T]): seq[T] = @x
block:
  let aint = [1, 2, 3]
  assert aint.testToSeq == @[1, 2, 3]
  let astr = ["foo", "bar"]
  assert astr.testToSeq == @["foo", "bar"]

block:
  let sint = @[3, 2, 1]
  assert sint.testToSeq == @[3, 2, 1]
  let sstr = @["bar", "foo"]
  assert sstr.testToSeq == @["bar", "foo"]

# issue #2837: a view returned from a by-value parameter must not point into the
# callee's copy. A short string keeps its characters inline, so the parameter
# has to be passed by reference — inlined or not, called directly or through a
# proc variable. Reading the characters back is not a reliable check (a dead
# frame often still holds them), the address is.
func head(s: string): openArray[char] {.readonlyView.} = s.toOpenArray(0, 1)

func headAt(s: string; at: int): openArray[char] {.noinline, readonlyView.} =
  result = s.toOpenArray(at, at + 1)

proc viewsOfByValueParams =
  let short = "abc"
  let all = short.toOpenArray(0, 2)
  let base = cast[uint](addr all[0])
  let v = head(short)
  assert v.len == 2 and cast[uint](addr v[0]) == base
  let w = headAt(short, 1)
  assert w.len == 2 and cast[uint](addr w[0]) == base + 1
  let p: proc (s: string; at: int): openArray[char] {.nimcall.} = headAt
  let x = p(short, 0)
  assert cast[uint](addr x[0]) == base
  let long = "abcdefghijklmnopqrstuvwxyz"
  let y = headAt(long, 24)
  assert y[0] == 'y' and y[1] == 'z'

viewsOfByValueParams()

# `toOpenArray(a, first, last)` on an array takes indices of the array's index
# type, as `a[i]` does (ported from Nim 2's tests/system/tsystem_misc.nim and
# tests/vm/topenarrays.nim).
proc echoAll(a: openArray[int]) =
  for x in a: echo x
  echo "--"

block:
  var arr: array[8..12, int] = [11, 12, 13, 14, 15]
  echoAll(toOpenArray(arr, 8, 12))
  echoAll(toOpenArray(arr, 9, 8))
  echoAll(toOpenArray(arr, 0, -1))
  echoAll(toOpenArray(arr, 1, 0))
  var arrNeg: array[-3 .. -1, int] = [1, 2, 3]
  echoAll(toOpenArray(arrNeg, -3, -1))
  echoAll(toOpenArray(arrNeg, 0, -1))
  echoAll(toOpenArray(arrNeg, -3, -4))
  var a34: array[3..4, int] = [1, 2]
  assert a34.toOpenArray(3, 4) == [1, 2]
  assert a34.toOpenArray(3, 4).len == 2
  assert a34.toOpenArray(3, 3).high == 0
  assert a34.toOpenArray(3, 4).toOpenArray(0, 0) == [1]

# with an enum, char or bool index type, `first` and `last` may be of that type
block:
  type Color = enum red, green, blue
  var e: array[Color, int] = [1, 2, 4]
  echoAll(toOpenArray(e, green, blue))
  var c: array['a'..'c', int] = [1, 2, 4]
  echoAll(toOpenArray(c, 'b', 'c'))
  var b: array[bool, int] = [1, 2]
  echoAll(toOpenArray(b, false, true))
  echoAll(toOpenArray(b, true, true))
