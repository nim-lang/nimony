# Unsigned `div`/`mod` owe a non-zero divisor too.
import std/syncio

proc opaque(x: uint32): uint32 {.noinline.} = x

let z = opaque(0'u32)
echo 1'u32 mod z
