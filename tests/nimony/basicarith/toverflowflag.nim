
import std / [syncio]

proc main(a, b: int) =
  {.keepOverflowFlag.}:
    let x {.used.} = a + b
    echo overflowFlag()

proc main32(a, b: int32) =
  {.keepOverflowFlag.}:
    let x {.used.} = a + b
    echo overflowFlag()

main(1, high(int))
main32(1'i32, high(int32))

# A pragma block with several pragmas: each one applies, in any order.
var calls = 0

func castFirst(a, b: int): bool =
  {.cast(noSideEffect), keepOverflowFlag, cast(assumeSync).}:
    inc calls
    let x {.used.} = a + b
    result = overflowFlag()

func castLast(a, b: int): bool =
  {.keepOverflowFlag, cast(noSideEffect), cast(assumeSync).}:
    inc calls
    let x {.used.} = a + b
    result = overflowFlag()

echo castFirst(1, high(int)), " ", castLast(1, high(int)), " ", castFirst(1, 1), " ", calls

# Float arithmetic in the block is ordinary arithmetic.
proc mainFloat(a, b: float) =
  {.keepOverflowFlag.}:
    echo a + b - a * b

mainFloat(3.0, 2.0)

# Only signed operations set the flag: a wrapping unsigned `+` after a signed
# `+` that does not overflow leaves it unset.
proc mainUnsigned(a, b: uint32; c, d: int) =
  {.keepOverflowFlag.}:
    let s {.used.} = c + d
    let u {.used.} = a + b
    echo overflowFlag()

mainUnsigned(high(uint32), 1'u32, 1, 1)
