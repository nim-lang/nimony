# bug #384: `nimcall` is the default calling convention, so `seq[Plain]` and
# the seq of a plain proc's type are one instance; `.closure` stays another type.
import std/syncio
import deps/mnimcallseq

proc triple(x: int): int = x * 3
let s: seq[Plain] = @[triple]
echo s[0](3)
let t: seq[proc (x: int): int] = fromPlain
echo t[0](4)
let u: seq[proc (x: int): int {.closure.}] = @[]
echo u.len
