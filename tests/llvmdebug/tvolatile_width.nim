# The .ll.once sidecar checks that each access is volatile and at the cell width.
import std/[syncio, volatile]

proc sample() =
  var x = 0'u8
  volatileStore(addr x, 7'u8)
  echo volatileLoad(addr x)
sample()

var y = 0'u32
volatileStore(addr y, 42'u32)
echo volatileLoad(addr y)
