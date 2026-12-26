import std/assertions
import deps/mimportcvar

{.emit: "int cvar = 11;"}
{.emit: "int cvarInMainModule = 33;".}

var cvarInMainModule {.importc: "cvarInMainModule".}: int32

assert cvar == 11
assert cvarInModule == 22
assert cvarInMainModule == 33

{.emit: "int cvarNodecl = 44;".}
var cvarNodecl {.importc: "cvarNodecl", nodecl.}: int32
assert cvarNodecl == 44

{.build("C", "ctestvars.c").}
var cvarInDotC {.importc: "cvarInDotC", header: "ctestvars.h".}: int32
assert cvarInDotC == 55

assert cvarInDotCInModule == 66

{.emit:"""
const int TEST1 = 123;
#define TEST2 321
""".}

let
  TEST0 = 1
  TEST1 {.importc, nodecl.}: cint
  TEST2 {.importc: "TEST2", nodecl.}: cint

assert TEST0 == 1
assert TEST1 == 123
assert TEST2 == 321

# a proc type under `push nodecl` (nimony-bugs-llms#624)
{.push nodecl.}
type IntFn = proc (x: cint): cint {.cdecl.}
{.pop.}
proc dbl(x: cint): cint {.cdecl.} = x * 2
let f: IntFn = dbl
assert f(20) == 40

# A pushed `nodecl` is for the imported types. C code has no declaration of
# the others and of their fields.
proc inc1(x: int): int = x + 1
{.push nodecl.}
type
  Hooks = object
    f: proc (x: int): int {.nimcall.}
    a: array[3, int]
  Count = object
    n: int
{.pop.}
let hooks = Hooks(f: inc1, a: [1, 2, 3])
assert hooks.f(2) == 3
assert hooks.a[2] == 3
assert Count(n: 4).n == 4

# An imported type keeps the pushed `nodecl`, whatever the order: a second
# declaration of `CHooks` would be an error in C.
{.emit: "typedef struct { NI (*f)(NI); NI a[3]; } CHooks;".}
{.push nodecl.}
{.push importc.}
type CHooks = object
  f: proc (x: int): int {.nimcall.}
  a: array[3, int]
{.pop.}
{.pop.}
proc useCHooks() =
  let h = CHooks(f: inc1, a: [1, 2, 3])
  assert h.f(2) == 3
  assert h.a[2] == 3
useCHooks()
