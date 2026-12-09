# Direct `copyMem(addr …)` calls that shoggoth's `memidioms` pass turns into
# `copyMemIns` rows: a register temporary round-tripped through two copies,
# by pointer params and by element addresses alike.

import std / syncio

func bswap64(x: uint64): uint64 {.intrinsic: "Bswap".}

proc show(a: openArray[uint8]): string =
  result = ""
  for x in a: result.add $int(x) & " "

proc swapTmp(src: pointer; dst: pointer) =
  var tmp = 0'u64
  copyMem(addr tmp, src, 8)
  tmp = bswap64(tmp)
  copyMem(dst, addr tmp, 8)

var src = [1'u8, 2, 3, 4, 5, 6, 7, 8]
var dst: array[8, uint8]
swapTmp(addr src, addr dst)
echo show(dst)

var tmp2 = 0'u64
copyMem(addr tmp2, addr src[0], 8)
tmp2 += 1
var dst2: array[8, uint8]
copyMem(addr dst2[0], addr tmp2, 8)
echo show(dst2)
