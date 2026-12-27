# Issue #2774: every statement of an `{.assembler.}` body is one instruction,
# and a `for` is whatever its iterator expands to. It is refused at the loop,
# before any back end sees the body.

proc deci(d: var int) {.instruction: "dec".}
proc test(a, b: uint64) {.instruction: "test".}
proc zf(): bool {.instruction: "zf".}

iterator inRegister(): int =
  var i {.register: "rcx".}: int
  i = 3
  yield i

proc withBreak(x {.register: "rdi".}: uint64): int {.assembler.} =
  var v {.register: "rdi".}: uint64
  var n {.register: "rax".}: int
  n = 0
  for k in 0 .. 63:
    test(v, v)
    if zf(): break
  result = n

proc plain(a {.register: "rdi".}: int): int {.assembler.} =
  var r {.register: "rax".}: int
  r = a
  for k in 0 .. 3:
    deci(r)
  result = r

proc registersOnly(a {.register: "rdi".}: int): int {.assembler.} =
  var r {.register: "rax".}: int
  r = a
  for k in inRegister():
    deci(r)
  result = r

proc neverInstantiated[T](a {.register: "rdi".}: int): int {.assembler.} =
  var r {.register: "rax".}: int
  r = a
  for k in inRegister():
    deci(r)
  result = r

proc inConst[T](a {.register: "rdi".}: int): int {.assembler.} =
  # valid: this loop runs at compile time
  const bytes = (block:
    var s = 0
    for i in 0 ..< sizeof(T): s += 1
    s)
  var r {.register: "rax".}: int
  r = a
  when bytes == 8: deci(r)
  result = r

discard withBreak(1'u64)
discard plain(5)
discard registersOnly(5)
