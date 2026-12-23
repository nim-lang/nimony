# A signed divisor the prover cannot see (it comes back from a call) keeps the
# run-time check: division by zero terminates the program.
import std/syncio

proc opaque(x: int32): int32 {.noinline.} = x

let z = opaque(0'i32)
echo 1'i32 div z
