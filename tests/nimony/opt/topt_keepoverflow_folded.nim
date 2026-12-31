import std/syncio

# `{.keepOverflowFlag.}` asks the backend for an overflow-CHECKED operation whose
# result goes into a temp and whose overflow sets a flag instead of raising.
# With a constant operand such as `x * 1`, `x + 0` or `x * 0` it cannot overflow,
# but it still sets the flag, so the optimizer must not replace it by its value.
# The CPU's flag would then be that of an earlier instruction. The same shape comes
# from `newSeq[T](1)`: `1 * sizeof(T)`.
#
# Both directions matter here: these operations must compile and report no overflow,
# AND a genuine overflow must still be reported.

func mulFolded(x: int): int =
  {.keepOverflowFlag.}:
    result = x * 1
    if overflowFlag(): result = -1

func addFolded(x: int): int =
  {.keepOverflowFlag.}:
    result = x + 0
    if overflowFlag(): result = -1

func zeroFolded(x: int): int =
  {.keepOverflowFlag.}:
    result = x * 0
    if overflowFlag(): result = -1

func mulChecked(x, y: int): int =
  {.keepOverflowFlag.}:
    result = x * y
    if overflowFlag(): result = -1

# The addition before the checked operation wraps, which sets the CPU's flag.

proc mulAfterWrap(x, y: int; p: var int): int {.noinline.} =
  p = p + y
  {.keepOverflowFlag.}:
    result = x * 1
    if overflowFlag(): result = -1

proc addAfterWrap(x, y: int; p: var int): int {.noinline.} =
  p = p + y
  {.keepOverflowFlag.}:
    result = x + 0
    if overflowFlag(): result = -1

proc subAfterWrap(x, y: int; p: var int): int {.noinline.} =
  p = p + y
  {.keepOverflowFlag.}:
    result = x - 0
    if overflowFlag(): result = -1

proc zeroAfterWrap(x, y: int; p: var int): int {.noinline.} =
  p = p + y
  {.keepOverflowFlag.}:
    result = x * 0
    if overflowFlag(): result = -1

# In a proc of its own, so that `newSeq` is inlined and `1 * sizeof(int32)` appears.
proc seqOfInt32 =
  var s = newSeq[int32](1)
  s[0] = 6'i32
  echo s.len, " ", s[0]

proc main =
  echo mulFolded(7)
  echo addFolded(7)
  echo zeroFolded(7)
  echo mulChecked(6, 7)
  # 2^62 * 4 = 2^64: the check must still fire on the path the optimizer left alone.
  var big = 0x4000_0000_0000_0000
  var four = 4
  echo mulChecked(big, four)
  # `newSeq[T](1)` is what found this: its `size * sizeof(T)` is `1 * sizeof(T)`.
  var s = newSeq[int](1)
  s[0] = 5
  echo s.len, " ", s[0]
  seqOfInt32()
  var p = high(int)
  echo mulAfterWrap(7, 1, p)
  p = high(int)
  echo addAfterWrap(7, 1, p)
  p = high(int)
  echo subAfterWrap(7, 1, p)
  p = high(int)
  echo zeroAfterWrap(7, 1, p)

main()
