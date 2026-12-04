# A C callee owes only the low bits of a narrow integer, in both directions
# (nimony#3304): the result of a call through a `cdecl` proc pointer, and the
# parameters of a `cdecl` callback C calls.

import std/syncio

{.compile: "narrow.c".}

type NegFn = proc (a: cint): cint {.cdecl.}

proc narrowNeg(a: cint): cint {.importc: "narrowNeg", cdecl.}
proc narrowNegPtr(): NegFn {.importc: "narrowNegPtr", cdecl.}
proc callNarrowCb(f: proc (x: cint; y: int8): int64 {.cdecl.}): int64 {.importc: "callNarrowCb", cdecl.}

func cb(x: cint; y: int8): int64 {.cdecl.} = x.int64 * 100 + y.int64

let f = narrowNegPtr()
echo narrowNeg(0).int, " ", narrowNeg(0).int < 0
echo f(0).int, " ", f(0).int < 0
echo callNarrowCb(cb)
