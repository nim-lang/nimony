# `$` of an enum: hexer generates one `$` per enum type, under a name
# DCE deduplicates across modules.

import std/syncio
import deps/menumtostr

type
  Holey = enum
    h1 = 1, h3 = 3

proc local[T](x: T) =
  # a local enum of a generic instantiated more than once
  type Mode = enum
    fast, slow
  let m = slow
  echo $m, " ", $fast

local(1)
local("x")

proc generic[T: enum](x: T): string = $x

showShade(dark)
echo $light # the same enum's `$`, needed in a second module
echo generic(light)
echo $h3
const c = $h1
echo c
let r: range[light..dark] = dark
echo $r
