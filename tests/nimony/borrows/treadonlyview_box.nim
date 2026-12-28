# What a `.readonlyView` stored in an object must not restrict (#3591).
import std/[syncio, assertions]

type
  Box = object
    data: openArray[char]
    n: int

func view(s: string): Box {.readonlyView.} =
  var b = Box(data: s.toOpenArray())
  b.n = 3
  result = b
  result.n = 4

func same(x: openArray[char]): openArray[char] = x

func viaLocal(x: openArray[char]): openArray[char] =
  var v = x
  result = v

proc setData(b: var Box; d: openArray[char]) =
  b.data = d

proc ownFields(s: string) =
  var b = view(s)
  assert b.n == 4
  b.n = 5
  inc b.n
  assert b.n == 6
  assert b.data[0] == 'a'

proc rebind(s: string; w: var openArray[char]) =
  var b = Box(data: s.toOpenArray(), n: 1)
  assert b.data.len == 3
  b.data = w
  assert b.data.len == 2
  b = Box(data: w, n: 2)
  assert b.n == 2

proc writable(w: var openArray[char]) =
  var b = Box(data: w)
  b.data[0] = 'X'
  var t = (w, 1)
  t[0][1] = 'Y'

ownFields("abc")
var buf = ['1', '2']
rebind("abc", buf)
writable(buf)
assert buf[0] == 'X' and buf[1] == 'Y'
assert same(buf)[0] == 'X' and viaLocal(buf)[1] == 'Y'
var target = Box(data: buf)
setData(target, buf)
echo "ok"
