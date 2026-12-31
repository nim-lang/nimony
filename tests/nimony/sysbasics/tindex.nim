import std/assertions

proc main() =
  var arr: array[3, int] = [1, 2, 3]
  var str: string = "hello"
  var cstr: cstring = "world"
  let x = arr[1]
  let xt {.used.}: int = x
  arr[1] = x
  let y = str[1]
  let yt {.used.}: char = y
  str[1] = y
  let z = cstr[1]
  let zt: char = z
  cstr[1] = zt

  var tup: tuple[a: int, b: string, c: bool] = (1, "hello", true)
  let t1 = tup[0]
  let t1t: int = t1
  tup[0] = t1t
  let t2 = tup[1]
  let t2t: string = t2
  tup[1] = t2t
  let t3 = tup[2]
  let t3t: bool = t3
  tup[2] = t3t

# `[]=` for BackwardsIndex (Nim 2 lib/system/indices.nim)
proc backwards() =
  var s = @[1, 2, 3]
  s[^1] = 7
  assert s[2] == 7
  var a = [1, 2, 3]
  a[^1] = 9
  assert a[2] == 9
  var a2: array[2..4, int] = [1, 2, 3]
  a2[^1] = 4
  assert a2[4] == 4
  var str = "abc"
  str[^1] = 'z'
  assert str == "abz"
  var oa = @[1, 2, 3]
  proc setLast(x: var openArray[int]) = x[^2] = 5
  setLast(oa)
  assert oa[1] == 5

backwards()

# `x[^i]` and `x[^i] = v` evaluate `x` once
type Counted = object
  calls: int
  s: seq[int]
  str: string

proc take(q: var seq[seq[int]]): seq[int] = q.pop()
proc items(o: var Counted): var seq[int] =
  inc o.calls
  result = o.s
proc text(o: var Counted): var string =
  inc o.calls
  result = o.str
proc triple(calls: var int): array[3, int] =
  inc calls
  result = [1, 2, 3]

proc backwardsOnce() =
  var q = @[@[1], @[2, 3, 4]]
  assert take(q)[^1] == 4
  assert q.len == 1

  var o = Counted(calls: 0, s: @[1, 2, 3], str: "abc")
  o.items()[^1] = 5
  assert o.calls == 1
  assert o.s[2] == 5

  o.calls = 0
  o.text()[^1] = 'z'
  assert o.calls == 1
  assert o.str == "abz"

  o.calls = 0
  assert o.text()[^2] == 'b'
  assert o.calls == 1

  var calls = 0
  assert triple(calls)[^3] == 1
  assert calls == 1

backwardsOnce()

# `a[^i]` of an array or a `var openArray` is a location
type
  Color = enum red, green, blue
  Point = object
    x: int
  Holder = object
    a: array[3, int]
  Shape = object
    case
    of Circle:
      radius: int
    of Empty:
      discard

proc bump(x: var int) = x += 100

proc bumpLast(x: var openArray[int]) =
  x[^1] += 1
  inc x[^2]
  bump x[^3]

func bumpGeneric[N: static int; T](x: var array[N, T]; v: T) =
  x[^1] = v
  x[^2] = x[^1]

proc swapEnds[T](x: var array[2, T]) =
  swap(x[^1], x[^2])

proc backwardsLocation() =
  var a = [1, 2, 3]
  a[^1] += 1
  inc a[^2]
  bump a[^3]
  assert a == [101, 3, 4]
  bumpLast a
  assert a == [201, 4, 5]
  var s = @[1, 2, 3]
  bumpLast s
  assert s == @[101, 3, 4]
  bumpGeneric a, 7
  assert a == [201, 7, 7]

  var m = [[1, 2], [3, 4]]
  m[^1][^1] = 9
  assert m[1][1] == 9
  for x in mitems(m[^2]): x = 5
  assert m[0] == [5, 5]

  var q: array[2, seq[int]] = [@[1], @[2]]
  q[^1].add 9
  swap(q[^1], q[^2])
  assert q[0] == @[2, 9]
  assert q[1] == @[1]

  swapEnds q
  assert q[0] == @[1]
  assert q[1] == @[2, 9]

  var h = Holder(a: [1, 2, 3])
  h.a[^1] += 4
  assert h.a[2] == 7
  let p = addr h.a
  p[][^2] += 4
  assert h.a[1] == 6

  # the index counts from the end of the array's own index range
  var colors: array[Color, int] = [1, 2, 3]
  colors[^1] += 1
  assert colors[blue] == 4
  var chars: array['a'..'c', int] = [1, 2, 3]
  chars[^3] += 1
  assert chars['a'] == 2
  var shifted: array[2..4, int] = [1, 2, 3]
  shifted[^1] += 1
  assert shifted[4] == 4
  var top: array[high(int)-1 .. high(int), int] = [1, 2]
  top[^1] += 1
  assert top[high(int)] == 3

  # the array and the index are evaluated once
  var calls = 0
  proc next(calls: var int): int =
    inc calls
    result = 1
  a[^next(calls)] += 1
  assert calls == 1
  assert a[2] == 8

backwardsLocation()

# forms that need the location itself, not a copy
proc backwardsAddr() =
  var pts = [Point(x: 1), Point(x: 2)]
  let p = addr pts[^1].x
  p[] = 7
  assert pts[1].x == 7
  var shapes = [Shape.Empty(), Shape.Circle(radius: 1)]
  case shapes[^1]
  of Circle(r): r = 5
  of Empty(): discard
  case shapes[1]
  of Circle(r): assert r == 5
  of Empty(): assert false

backwardsAddr()

const nested = [[1, 2], [3, 4]]
const lastOfNested = nested[^1][^2]
assert lastOfNested == 3
