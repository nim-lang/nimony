# Thread-local variables of a program that the system linker links, because of the C
# file: every thread starts with the initial values and has its own copies.

import std/[syncio, rawthreads]

{.compile: "square.c".}

proc square(x: cint): cint {.importc, cdecl.}

var
  small {.threadvar.}: int8
  count {.threadvar.}: int
  ratio {.threadvar.}: float32
  cells {.threadvar.}: array[5, int16]
  text {.threadvar.}: string

proc change(by: int) =
  small = small - int8(by)
  count = count + int(square(cint(by)))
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
