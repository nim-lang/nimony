# issue #802

import std/assertions

{.emit: "int x = 123;".}
var cx {.importc: "x", nodecl.}: int32
assert cx == 123

{.emit: """char* strFunc() {
  return "Hello\\World\n";
}
""".}
proc cstrFunc(): cstring {.importc: "strFunc", nodecl.}
assert cstrFunc().borrowCStringUnsafe() == "Hello\\World\n"

{.emit: r"char* str = ""foo\\bar\nbaz"";".}
var cstr {.importc: "str", nodecl.}: cstring
assert cstr.borrowCStringUnsafe == "foo\\bar\nbaz"

# An emit array in a generic body keeps every element at instantiation.
proc addOne[T](x: T): T =
  var r: T = x
  {.emit: [r, " += 1;"].}
  result = r

proc addTwo[T](x: T): T =
  var r: T = x
  {.emit: ["/* first element is a string */ ", r, " += 2;"].}
  result = r

assert addOne(41) == 42
assert addOne(1.5) == 2.5
assert addTwo(40) == 42

# A toplevel emit names a toplevel var declared above it.
var emittedGlobal = 7
{.emit: ["static long long readEmittedGlobal(void) { return ", emittedGlobal, "; }"].}
proc readEmittedGlobal(): int64 {.importc, nodecl.}
assert readEmittedGlobal() == 7

# `p.a` through a `ptr` is an implicit dereference in an emit, too
# (nimony-bugs-llms#621)
type EmitObj = object
  a, b: int
proc setViaPtr(p: ptr EmitObj): int =
  let u = p.a
  {.emit: [p.a, " = 9;"].}
  result = u + p.a
var emitObj = EmitObj(a: 3, b: 4)
assert setViaPtr(addr emitObj) == 12

# An emit in a nested `.closure` proc names a captured local
# (nimony-bugs-llms#627)
proc captureEmit(n: int): int =
  var x = n
  proc inner() {.closure.} =
    {.emit: [x, " = ", x, " + 100;"].}
  let a = x
  inner()
  result = a + x
assert captureEmit(1) == 102

# ... and in a `.closure` iterator body, a local that lives in the frame
iterator frameEmit(n: int): int {.closure.} =
  var t = n
  yield t
  {.emit: [t, " = ", t, " + 100;"].}
  yield t
var emitSeen = 0
for v in frameEmit(1): emitSeen += v
assert emitSeen == 102
