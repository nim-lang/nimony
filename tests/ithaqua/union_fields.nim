# A `{.union.}` constructor names one member; the bytes that member does not
# cover are zero.
import std/syncio

type
  U {.union.} = object
    bytes: array[8, uint8]
    c: char
  Holder = object
    u: U
    e: char

proc main() =
  var h = Holder(u: U(bytes: [1'u8, 2, 3, 4, 5, 6, 7, 8]), e: 'e')
  echo h.u.bytes[7], h.e
  h = Holder(u: U(c: 'A'), e: 'f')
  echo h.u.c, h.u.bytes[1], h.u.bytes[7], h.e
  h = default(Holder)
  echo h.u.bytes[0]

main()
