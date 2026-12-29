# `var openArray[T]` is another spelling of `MutOpenArray[T]` (#3591).
import std/[syncio, assertions, algorithm]

type
  Holder = object
    m: MutOpenArray[int]
  View = openArray[int]

proc fill(a: var openArray[int]; x: int) =
  for i in 0 ..< a.len: a[i] = x

proc sum(a: openArray[int]): int =
  result = 0
  for x in a: result += x

proc nested(a: var openArray[int]) =
  fill a, 3 # passes the view on
  a[0] = 9
  inc a[1]
  for x in mitems(a): x += 1
  for i, x in mpairs(a): x += i
  a[^1] = a[^1] * 2
  assert sum(a) == a[0] + a[1] + a[2] # converts to an `openArray`

proc storedView(a: var openArray[int]) =
  let h = Holder(m: a) # writable no matter what holds it
  h.m[0] = 100

# the rewrite is syntactic: neither an alias nor a `T` triggers it
proc viaAlias(x: var View) = assert x.len == 2
proc viaTypeParam[T](x: var T) = discard
proc notRewritten(a: openArray[int]) =
  var b = a
  viaAlias b
  viaTypeParam b

proc keepsLength(s: var seq[int]) =
  if s.len > 1:
    fill s, 4
    {.assert: s.len > 1.}
    s[1] = 5

proc ownBorrow(s: var seq[int]) =
  let v = toMutOpenArray(s, 0, 0) # no conflict with the borrow it starts
  v[0] = 6

var s = @[1, 2, 3]
nested s
echo s[0], " ", s[1], " ", s[2]
storedView s
echo s[0]
var arr = [5, 4, 3]
fill toMutOpenArray(arr, 1, 2), 7
echo arr[0], arr[1], arr[2]
notRewritten [1, 2]
var t = @[3, 2]
keepsLength t
ownBorrow t
echo t[0], t[1]
sort t
echo t[0], t[1]
