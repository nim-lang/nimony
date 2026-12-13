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

# A user's `$` wins over the built-in one wherever it is visible: overload
# resolution picks it before anything becomes `(enumtostr x)`.
type
  Own = enum
    o1, o2

func `$`(x: Own): string = "own"

echo $warm
echo $o2
const k = $cold
echo k
proc inner =
  type Inner = enum
    p, q
  func `$`(x: Inner): string = "inner"
  echo $q
inner()
# a checked generic binds `$` at its definition: the built-in one
echo generic(o1)
