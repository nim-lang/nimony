# planetis-m/nimony-bugs-llms#964: eight live locals, then `H[k] += v` folded
# into one read-modify-write per element of a global array. Each fold leaked
# the staging register that held `&H`, and the eighth ran out.
import std/syncio
var H: array[8, int]
proc p() =
  {.cast(assumeSync).}:
    var a = H[0]
    var b = H[1]
    var c = H[2]
    var d = H[3]
    var e = H[4]
    var f = H[5]
    var g = H[6]
    var h = H[7]
    H[0] += a; H[1] += b; H[2] += c; H[3] += d
    H[4] += e; H[5] += f; H[6] += g; H[7] += h
p()
echo H[7]
