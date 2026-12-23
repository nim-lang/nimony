import std / [syncio]

type
  SizeEnum {.size: sizeof(cint).} = enum
    a = 0
    b = 1 shl 0
    c = 1 shl 1

  SmallEnum {.size: 1.} = enum
    p, q, r

  HoleyEnum = enum
    x = 0
    y = 3
    z = 5

echo sizeof(SizeEnum)
echo sizeof(SmallEnum)
echo ord(y)
echo ord(z)
echo $x
echo $z
echo ord(c)

# a sized enum with a negative value has a signed base type
type
  NegSmall {.size: 1.} = enum ns1 = -3, ns2 = 4
  NegWide {.size: 2.} = enum nw1 = -3, nw2 = 4
var vs = ns1
var vw = nw1
echo ord(vs), " ", ord(vw), " ", vs < ns2, " ", ns1 in {ns1, ns2}

# `bool` of a 1-byte enum is a conversion between two same-size types the
# native back end must still bind apart
proc nonZero(e: SmallEnum): bool {.noinline.} = bool(e)
echo nonZero(r), " ", nonZero(p)

# a compile-time `sizeof` honours the `size` pragma too
const
  sizeOfSized = sizeof(SizeEnum)
  sizeOfNegSmall = sizeof(NegSmall)
  sizeOfUnsized = sizeof(HoleyEnum)
echo sizeOfSized, " ", sizeOfNegSmall, " ", sizeOfUnsized
