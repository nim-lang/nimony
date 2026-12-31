import std/syncio

# A checked operation sets the overflow flag besides computing its value. CSE used
# to compute `x * y` once and give the checked copy the temp: the overflow was lost.

proc uncheckedFirst(x, y: int; p: var int): int {.noinline.} =
  p = x * y
  {.keepOverflowFlag.}:
    result = x * y
    if overflowFlag(): result = -1

proc checkedFirst(x, y: int; p: var int): int {.noinline.} =
  {.keepOverflowFlag.}:
    result = x * y
    if overflowFlag(): result = -1
  p = x * y

proc checkedTwice(x, y: int; p: var int): int {.noinline.} =
  {.keepOverflowFlag.}:
    p = x * y
    if overflowFlag(): p = -3
  {.keepOverflowFlag.}:
    result = x * y
    if overflowFlag(): result = -1

var p = 0
# high(int) * 2 wraps to -2
echo uncheckedFirst(high(int), 2, p), " ", p
echo checkedFirst(high(int), 2, p), " ", p
echo checkedTwice(high(int), 2, p), " ", p
echo uncheckedFirst(6, 7, p), " ", p
echo checkedFirst(6, 7, p), " ", p
echo checkedTwice(6, 7, p), " ", p
