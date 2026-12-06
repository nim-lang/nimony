import std/syncio

# A set constructor with RUNTIME elements for a set that fits a machine word
# (1, 2, 4 and 8 bytes). The element is widened to a `uint` temp; the `mod` that
# picks its bit is typed by the set's width, so the element has to be narrowed
# to that width too. C converts implicitly and hid the mismatch; the native
# backend rejected it ("expected (u 8), got (u 64)").

type
  Ev = enum evRead, evWrite                   # 1 byte
  E16 = enum a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11  # 2 bytes
  N32 = range[0..31]                          # 4 bytes
  N64 = range[0..63]                          # 8 bytes

proc pick(x: int): Ev = (if x == 1: evRead else: evWrite)
proc pick16(x: int): E16 = (if x == 1: a0 else: a10)
proc pick32(x: int): N32 = (if x == 1: 0 else: 31)
proc pick64(x: int): N64 = (if x == 1: 0 else: 63)

proc main =
  let dir = pick(2)
  var fired = default(array[2, set[Ev]])
  fired[0] = {dir}
  fired[0].incl pick(1)
  echo fired[0] == {evRead, evWrite}, " ", fired[1] == {}

  let e = pick16(2)
  let s16 = {e, a1}
  echo a10 in s16, " ", a1 in s16, " ", a9 in s16, " ", card(s16)

  let n = pick32(2)
  let s32 = {n, N32(0)}
  echo 31 in s32, " ", 0 in s32, " ", 30 in s32, " ", card(s32)

  let m = pick64(2)
  let s64 = {m}
  echo 63 in s64, " ", 0 in s64, " ", card(s64)

main()
