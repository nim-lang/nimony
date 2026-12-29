# `cchar` holds the ordinals 0..255 like the `char` it aliases, also where C's
# `char` is signed.
import std/syncio

type Obj = object
  c: cchar
  a: array[2, cchar]

const Top = cchar('\xff')

proc kind(c: cchar): string =
  case c
  of '\0'..'\x7f': result = "low"
  of '\x80'..'\xfe': result = "high"
  of '\xff': result = "top"

proc check(c: cchar; o: Obj; i: int) =
  echo c == '\xff', " ", c > '\x7f', " ", c < 'a', " ", '\x80' <= c
  echo ord(c), " ", uint32(c), " ", cast[int](c), " ", cast[int8](c)
  echo kind(c), " ", kind('\x90'), " ", kind('a')
  echo c in {'\x80'..'\xff'}, " ", c in {'a'}
  echo o.c == '\xff', " ", ord(o.a[i]), " ", ord(Top)
  var counts = default(array[char, int])
  counts[c] = 7
  echo counts['\xff'], " ", counts[c]
  var x = c
  let p = addr x
  echo ord(p[]), " ", p[] == Top

check('\xff', Obj(c: '\xff', a: [cchar('a'), '\xfe']), 1)
