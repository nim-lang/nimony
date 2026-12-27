import std/assertions

type
  Mask[M: static uint64] = object
    value: int
  Top = Mask[0x8000_0000_0000_0000'u64]
  Full = Mask[0xFFFF_FFFF_FFFF_FFFF'u64]

func bits[M: static uint64](x: Mask[M]): uint64 = M

# Each pair differs only in bit 63. Both type and routine instantiations
# must preserve the entire unsigned argument.
assert bits(Mask[0'u64](value: 0)) == 0'u64
assert bits(Top(value: 1)) == 0x8000_0000_0000_0000'u64
assert bits(Mask[0x7FFF_FFFF_FFFF_FFFF'u64](value: 2)) == 0x7FFF_FFFF_FFFF_FFFF'u64
assert bits(Full(value: 3)) == high(uint64)
