# A widening conversion from an unsigned integer (`uint8`, `uint16`, or `uint32`
# on 64-bit) to a wider signed integer preserves the operand's non-negative
# interval even when `pureOperand` also records equality with the source.
{.feature: "staticContracts".}

import std/assertions

type
  Entry = object
    idx8: uint8
    idx16: uint16
    idx32: uint32

func readU8(s: seq[int]; e: Entry): int =
  let i = int(e.idx8)
  if i < s.len:
    result = s[i]
  else:
    result = -1

func readU16(s: seq[int]; e: Entry): int =
  let i = int(e.idx16)
  if i < s.len:
    result = s[i]
  else:
    result = -1

func assignU16(s: seq[int]; e: Entry): int =
  var i = 0
  i = int(e.idx16)
  if i < s.len:
    result = s[i]
  else:
    result = -1

func readU16Range(e: Entry): range[0 .. 65535] =
  let i = int(e.idx16)
  result = i

func readU32Wide(e: Entry): range[0'i64 .. 4294967295'i64] =
  let i = int64(e.idx32)
  result = i

let data = @[10, 20, 30, 40]
let e = Entry(idx8: 1'u8, idx16: 2'u16, idx32: 3'u32)
assert readU8(data, e) == 20
assert readU16(data, e) == 30
assert assignU16(data, e) == 30
assert readU16Range(e) == 2
assert readU32Wide(e) == 3'i64
