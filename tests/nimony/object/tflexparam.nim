# An object with an `UncheckedArray` field is passed by pointer when its other
# fields make it large, also between modules and to hooks: a copy would
# overflow the stack here and leave the unchecked elements behind.
import std/syncio
import deps/mflexparam

type
  Buf = object
    big: array[2_000_000, int]
    tail: UncheckedArray[int]

proc last(x: Buf): int {.noinline.} = x.big[1_999_999]

proc call(f: proc (x: Flex): int64 {.nimcall.}; x: Flex): int64 = f(x)

let p = cast[ptr Buf](alloc(sizeof(Buf) + 64))
if p != nil:
  p.big[1_999_999] = 7
  echo last(p[])

let f = cast[ptr Flex](alloc0(sizeof(Flex) + 64))
if f != nil:
  f.a = 1
  f.d = 4
  f.tail[1] = 60
  echo sum(f[]), " ", call(sum, f[])

let a = cast[ptr Own](alloc0(sizeof(Own) + 64))
let b = cast[ptr Own](alloc0(sizeof(Own) + 64))
if a != nil and b != nil:
  a.a = 7
  a.s = "a string too long to be stored inline"
  a.tail[0] = 9'i32
  echo show(a[])
  `=copy`(b[], a[])
  echo show(b[])
  `=destroy`(b[])
