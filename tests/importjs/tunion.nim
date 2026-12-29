# A `{.union.}` constructor names one member; the bytes that member does not
# cover are zero.
import std/syncio

type
  U {.union.} = object
    bytes: array[8, uint8]
    i: int32
    c: char
  Holder = object
    k: int32
    u: U
    e: char

proc dirty(): U {.noinline.} =
  result = U(bytes: [255'u8, 255, 255, 255, 255, 255, 255, 255])
proc make(c: char): U {.noinline.} = U(c: c)

proc main() =
  echo dirty().i
  let u = make('A')
  echo u.c, " ", u.bytes[1], " ", u.bytes[7]
  var h = [default(Holder), Holder(k: 1, u: U(i: 0x01020304), e: 'e')]
  echo h[0].u.i, " ", h[1].k, h[1].u.bytes[0], h[1].u.bytes[4], h[1].e
  h[0].u = U(c: 'B')
  echo h[0].u.i, " ", h[0].e == '\0'

main()
