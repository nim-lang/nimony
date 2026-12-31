# A C callee owes only the low bits of a narrow integer, in both directions
# (nimony#3304): the result of a call through a `cdecl` proc pointer, and the
# parameters of a `cdecl` callback C calls.
#
# The C file makes the system linker link the program, so its thread-local variables
# go through an object file: every thread has its own copies of each size.

import std/[syncio, rawthreads]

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

var
  small {.threadvar.}: int8
  count {.threadvar.}: int
  ratio {.threadvar.}: float32
  cells {.threadvar.}: array[5, int16]
  text {.threadvar.}: string

proc change(by: int) =
  small = small - int8(by)
  count = count + int(narrowNeg(cint(by)))
  ratio = ratio + float32(by) / 2'f32
  cells[4] = cells[4] + int16(by)
  text.add "ab"

proc show(who: string) =
  echo who, " ", small, " ", count, " ", ratio, " ", cells[0], " ", cells[4], " ", text

proc work(arg: pointer) {.nimcall.} =
  show "new"
  change 3
  show "changed"

proc runInThread() {.raises.} =
  var t: RawThread
  create(t, work, nil)
  join t

try:
  change 10
  runInThread()
  change 1
  runInThread()
  show "main"
except:
  quit "cannot start a thread"
