# issue #2782: seq slicing must compile; the slice `[]` is a `func` that
# fills its fresh result through `rawData`.

import std/syncio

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
