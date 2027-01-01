# A `char` in storage that C declares is unsigned to Nimony, also where C's
# `char` is signed.
import std/syncio

type
  Inner {.importc: "struct inner", header: "tcharstorage.h", bycopy.} = object
    c: char
  Storage {.importc: "struct storage", header: "tcharstorage.h", bycopy.} = object
    c: char
    a: array[4, char]
    n: Inner
    p: ptr UncheckedArray[char]
    s: cstring
  Overlay {.importc: "union overlay", header: "tcharstorage.h", bycopy, union.} = object
    c: char
    i: cint
  CharAlias {.importc: "char", nodecl.} = char

proc makeStorage(): Storage {.importc: "make_storage", header: "tcharstorage.h".}
proc makeOverlay(): Overlay {.importc: "make_overlay", header: "tcharstorage.h".}
proc makeChar(): CharAlias {.importc: "make_char", header: "tcharstorage.h".}
var global {.importc: "storage_global", header: "tcharstorage.h".}: char

template check(what: string; e: untyped) =
  echo what, " ", ord(e), " ", e == '\xff', " ", e > '\x7f'
  case e
  of '\xff': discard
  else: echo "wrong branch"

proc main(i: int) =
  let f = makeStorage()
  check "field", f.c
  check "array field", f.a[i]
  check "nested field", f.n.c
  check "pointer field", f.p[0]
  check "cstring field", f.s[0]
  let u = makeOverlay()
  check "union", u.c
  check "result", makeChar()
main(1)
check "global", global
