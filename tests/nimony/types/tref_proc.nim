# `new` of a `ref` whose target is, or contains, a proc type.
import std/syncio
import deps/mref_proc

type
  Op = proc (x: int): int {.nimcall.}
  NilOp = nil proc (x: int): int {.nimcall.}
  Gen[T] = ref proc (x: T): T {.nimcall.}
  Holder = object
    f: Fn

proc dbl(x: int): int {.nimcall.} = x * 2
proc twice(x: string): string {.nimcall.} = x & x
proc add3(x: int; y = 3): int {.cdecl.} = x + y

proc main =
  var unnamed: ref proc (x: int): int {.nimcall.}
  new unnamed
  unnamed[] = proc (x: int): int {.nimcall.} = x * 3
  echo unnamed[](4)
  var named: ref Op
  new named
  named[] = dbl
  echo named[](4)
  var pragmas: ref proc (x: int; y = 3): int {.cdecl.}
  new pragmas
  pragmas[] = add3
  echo pragmas[](4, 5)
  var gen: Gen[string]
  new gen
  gen[] = twice
  echo gen[]("a")
  var pair: ref (NilOp, int)
  new pair
  pair[] = (NilOp(dbl), 6)
  echo pair[][1]
  let holder = Holder(f: addHundred())
  let list = @[holder.f]
  let f = list[0]
  echo f[](7)
  let inst = toRef[Op](dbl)
  echo inst[](4)
main()
