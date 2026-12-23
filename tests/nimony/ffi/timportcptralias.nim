# An `importc` alias of `pointer` or `cstring` keeps its C name in a signature,
# so a callback matches the C prototype that takes it.
import std/syncio

type
  ConstVoid {.importc: "const void*", nodecl.} = pointer
  ConstChar {.importc: "const char*", nodecl.} = cstring
  Cmp = proc (a, b: ConstVoid): cint {.cdecl.}

proc qsort(base: pointer; n, size: csize_t; cmp: Cmp) {.importc, header: "<stdlib.h>".}

proc compare(a, b: ConstVoid): cint {.cdecl.} =
  cast[ptr cint](a)[] - cast[ptr cint](b)[]

var a = [cint 3, 1, 2]
qsort(addr a, 3, csize_t sizeof(cint), compare)
echo a[0], " ", a[1], " ", a[2]

# C's `char` may be signed, the elements of a `cstring` are not:
proc show(s: ConstChar) =
  echo ord(s[1]), " ", s[1] == '\xff', " ", s[1] > '\x7f'
show ConstChar("a\xff")

# Nimony takes the alias and its base type for one type, also behind a `var`:
type Rec = object
  name: ConstChar
proc setName(d: var cstring; s: cstring) = d = s
proc first(r: var Rec): int =
  # the second read must see the store
  result = ord(r.name[0])
  setName(r.name, "b")
  result = result * 1000 + ord(r.name[0])
var r = Rec(name: ConstChar("a"))
echo first(r), " ", r.name

var v: ConstVoid = addr a[0]
var w: pointer = addr a[1]
swap(v, w)
echo cast[ptr cint](v)[], " ", cast[ptr cint](w)[]
