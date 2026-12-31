# issue #2602: a word-sized set casts to and from an integer (bit fields)
import std/[assertions, syncio]

type
  MyFlag* {.size: sizeof(cint).} = enum
    A
    B
    C
    D
  MyFlags = set[MyFlag]

  Small = enum
    X, Y, Z

func toNum(f: MyFlags): int = cast[cint](f)
func toFlags(v: int): MyFlags = cast[MyFlags](v)

assert toNum({}) == 0
assert toNum({A}) == 1
assert toNum({D}) == 8
assert toNum({A, C}) == 5
assert toFlags(0) == {}
assert toFlags(7) == {A, B, C}

assert cast[uint8]({X, Z}) == 5'u8
assert cast[set[Small]](2'u8) == {Y}
echo toNum({A, B, D}), " ", cast[uint8]({Y, Z})

# A set of 3, 5, 6 or 7 bytes is a byte array, not an integer. It casts like
# one: missing bytes are zero, bits above the target's size are dropped.
type
  Set3 = set[range[0..23]]
  Set4 = set[range[0..31]]
  Set5 = set[range[0..39]]
  Set6 = set[range[0..47]]
  Set7 = set[range[0..55]]
  Sparse = enum
    s0, s1, s23 = 23
  Low = range[-5..15]
  Wide {.size: 4.} = enum
    minusOne = -1, zero, five = 5

proc next(calls: var int; k: uint32): uint32 =
  inc calls
  result = k

proc oddSizes(k: uint64) =
  echo cast[uint64](cast[Set3](k)), " ", cast[uint64](cast[Set5](k)), " ",
       cast[uint64](cast[Set6](k)), " ", cast[uint64](cast[Set7](k))
  let s = cast[Set3](k)
  echo cast[uint8](s), " ", cast[uint16](s), " ", cast[uint32](s), " ", cast[int64](s)
  echo cast[uint64](cast[Set7](s)), " ", cast[uint32](cast[Set3](cast[Set5](k))), " ",
       cast[uint32](cast[Set4](s))

proc signedSource(a: int8; b: int32) =
  echo cast[uint32](cast[Set3](a)), " ", cast[uint64](cast[Set7](b))

proc elements(k: uint32) =
  let e = cast[set[Sparse]](k)
  echo s0 in e, " ", s1 in e, " ", s23 in e, " ", cast[uint32](e)
  let l = cast[set[Low]](k)
  echo -4 in l, " ", -5 in l, " ", cast[uint32](l)

proc uses(k: uint32) =
  var calls = 0
  if k > 0 and cast[uint32](cast[Set3](next(calls, k))) == k: echo "calls ", calls
  while cast[uint32](cast[Set3](next(calls, k))) == k and calls < 3: discard
  echo "calls ", calls
  echo cast[int32](cast[Wide](cast[Set3](5'u32))) # not the enum's first value

oddSizes(0xFFEE_DDCC_BB82_0302'u64)
signedSource(-2, -2)
elements(8388610)
uses(8388610)
echo cast[uint32]({s1, s23})
