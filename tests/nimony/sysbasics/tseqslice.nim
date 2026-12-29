# issue #2782: seq slicing must compile; the slice `[]` is a `func` that
# fills its fresh result through `rawData`.

import std/[syncio, assertions]

let data = @[1, 2, 3, 4]
let a = data[0..0]
echo a.len, " ", a[0]
let b = data[1..^1]
echo b.len, " ", b[0], " ", b[2]
let c = data[1..<3]
echo c.len, " ", c[0], " ", c[1]
let e = data[3..1]
echo e.len

let words = @["x", "yy", "zzz"]
let w = words[1..2]
echo w[0], " ", w[1]

# issue planetis-m/nimony-bugs-llms#685: slice assignment, ported from Nim 2's
# tests/system/tslices.nim (`myseq[0..2] = ...`, `mystr[0 .. ^2] = ...`)
var q = @[1, 2, 3, 4]
q[1 ..< 3] = @[9, 9, 9]
echo q.len, " ", q[1], " ", q[4]
q[0..2] = q[2..4]
echo q[0], q[1], q[2], q[3], q[4]
q[1 .. ^2] = @[7]
echo q.len, " ", q[0], " ", q[1], " ", q[2]

var sl = "abcdef"
sl[1 ..< 3] = "XYZ"
echo sl
sl[0..1] = "Zu"
echo sl
sl[1 .. ^2] = "xyz"
echo sl

proc testSpliceExtremeBounds() =
  # String slice assignment with extreme bounds (`high(int)`, `low(int)`, empty, `first > last`)
  var s = "hello world"
  s[6 .. high(int)] = "nim"
  assert s == "hello nim"

  s[0 .. high(int)] = "replaced"
  assert s == "replaced"

  s[low(int) .. -1] = "pre-"
  assert s == "pre-replaced"

  s[low(int) .. low(int)] = ">"
  assert s == ">pre-replaced"

  s[low(int) .. high(int)] = "abc"
  assert s == "abc"

  s[2 .. 1] = "XY"
  assert s == "abXYc"

  s[100 .. high(int)] = "!"
  assert s == "abXYc!"

  var es = ""
  es[0 .. high(int)] = "init"
  assert es == "init"
  es = ""
  es[low(int) .. -1] = "pre"
  assert es == "pre"
  es = ""
  es[3 .. 1] = "ins"
  assert es == "ins"

  # seq[int] slice assignment with extreme bounds
  var qi = @[10, 20, 30, 40]
  qi[2 .. high(int)] = @[99]
  assert qi == @[10, 20, 99]

  qi[0 .. high(int)] = @[1, 2, 3]
  assert qi == @[1, 2, 3]

  qi[low(int) .. -1] = @[0]
  assert qi == @[0, 1, 2, 3]

  qi[2 .. 1] = @[77, 88]
  assert qi == @[0, 1, 77, 88, 2, 3]

  qi[50 .. high(int)] = @[9]
  assert qi == @[0, 1, 77, 88, 2, 3, 9]

  var eqi: seq[int] = @[]
  eqi[0 .. high(int)] = @[42, 43]
  assert eqi == @[42, 43]
  eqi = @[]
  eqi[low(int) .. -1] = @[7]
  assert eqi == @[7]

  # seq[string] slice assignment (exercising heap string elements > 14 bytes)
  var qs = @["alpha_long_string_1", "beta_long_string_2", "gamma_long_string_3"]
  qs[1 .. high(int)] = @["omega_long_string_4"]
  assert qs == @["alpha_long_string_1", "omega_long_string_4"]

  qs[low(int) .. -1] = @["head_long_string_0"]
  assert qs == @["head_long_string_0", "alpha_long_string_1", "omega_long_string_4"]

  qs[0 .. high(int)] = @[]
  assert qs.len == 0
  qs[0 .. high(int)] = @["restored_long_string"]
  assert qs == @["restored_long_string"]

testSpliceExtremeBounds()
