# The anonymous type and its initializer must agree on packing.
import std/syncio

type
  Data {.union.} = object
    small: uint32
    big: uint64
  Pair {.packed.} = object
    tag: uint8
    value: Data
var p = default(Pair)
echo sizeof(Pair), ":", p.tag
