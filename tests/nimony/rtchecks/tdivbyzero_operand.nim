# A division followed by another operand keeps its run-time check, here an
# element of a tuple constructor (planetis-m/nimony-bugs-llms#984).
import std/syncio

proc opaque(x: int): int {.noinline.} = x

let z = opaque(0)
echo (1 div z, 1)[0]
