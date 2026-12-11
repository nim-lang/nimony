# A suspension point inside a `{.keepOverflowFlag.}:` block in a `.passive`
# proc. The block's body is split at the state labels and each piece keeps the
# pragmas; without the split the resume state was empty and the program hung.
import std/syncio

func six(): int {.passive.} = 6

func one(): int {.passive.} =
  result = 0
  {.keepOverflowFlag.}:
    discard six()
    inc result

proc two(a, b: int): int {.passive.} =
  result = 0
  {.keepOverflowFlag.}:
    let x {.used.} = a + b
    echo overflowFlag()
    result += six()
    let y {.used.} = a + b
    echo overflowFlag()
    result += six()

# The same with a `cast` before `keepOverflowFlag` in the block's pragmas.
proc castFirst(a, b: int): int {.passive.} =
  result = 0
  {.cast(uncheckedAssign), keepOverflowFlag.}:
    let x {.used.} = a + b
    echo overflowFlag()
    result += six()
    let y {.used.} = a + b
    echo overflowFlag()

proc main() {.passive.} =
  echo one()
  echo two(1, high(int))
  echo castFirst(1, high(int))

main()
