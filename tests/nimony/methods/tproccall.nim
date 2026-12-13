import std/syncio

type Parent = ref object of RootObj
type Child = ref object of Parent

method m(x: Parent) =
  echo "parent"

method m(x: Child) =
  echo "child"

proc main =
  var c = Child()
  if c != nil:
    procCall Parent(c).m()

main()

# A dispatched call casts the vtable slot to the method's type; a `.closure`
# parameter or result in it is the (fn, env) pair (#333).
type
  Fn = proc (x: int) {.closure.}
  Getter = proc (): int {.closure.}

method run(x: Parent; f: Fn) {.base.} = f(1)
method run(x: Child; f: Fn) = f(2)

method mk(x: Parent; k: int): Getter {.base.} =
  result = func (): int {.closure.} = k
method mk(x: Child; k: int): Getter =
  result = func (): int {.closure.} = k + 1

proc dispatchClosures =
  var total = 0
  let f: Fn = func (x: int) {.closure.} = total += x
  let p: Parent = Child()
  p.run(f)
  echo total
  echo p.mk(4)()

dispatchClosures()

# An inline proc type is the same parameter type in every override, whatever
# its parameters are named (#366).
type Other = ref object of Parent

method runInline(x: Parent; f: proc (x: int) {.closure.}) {.base.} = f(1)
method runInline(x: Child; f: proc (x: int) {.closure.}) = f(20)
method runInline(x: Other; f: proc (y: int) {.closure.}) = f(300)

proc dispatchInline =
  var total = 0
  let f = func (x: int) {.closure.} = total += x
  for p in [Parent(), Parent(Child()), Parent(Other())]: p.runInline(f)
  echo total

dispatchInline()

# `procCall` in a generic body: the instantiation checks the body again from
# its stored form.
proc staticBase[T](c: Child; tag: T) =
  procCall m(Parent(c))
  m(c)

proc staticPlain[T](p: Parent): int =
  procCall m(p)
  result = 0

staticBase(Child(), 1)
staticBase(Child(), "s")
echo staticPlain[int](Child())

# `procCall getFn()` calls `getFn`, not the proc it returns; the result is
# converted to the expected type.
proc hello() = echo "hello"
proc getFn(): proc () {.nimcall.} =
  echo "getFn"
  result = hello
func mkChild(p: Parent): Child = Child()

proc staticResult[T](p: Parent) =
  discard procCall getFn()
  let q: Parent = procCall mkChild(p)
  procCall m(q)

staticResult[int](Child())

# A checked `procCall` is checked again as a typed template argument and in
# compile-time positions of a generic body.
func one(): int = 1
func ret(x: int): int = x + 1
template same(x: typed): untyped = x
template twice(x: int): int = x * 2

proc compileTime[T](x: T) =
  const k = procCall one()
  var arr: array[procCall one(), int]
  echo k, " ", static(procCall one()), " ", arr.len

proc templateArgs(x: int) =
  echo procCall ret(x)
  echo twice(procCall ret(x))
  let a = same(procCall ret(x))
  echo a
  let r = same(procCall getFn())
  r()

compileTime(1)
templateArgs(3)

# A template body with `procCall`, outside any generic.
template staticInTemplate(p: Parent) =
  procCall m(p)

staticInTemplate(Child())

# A method as a `nimcall` value dispatches like a call of it (llms#717).
proc callWith(f: proc (x: Parent) {.nimcall.}; x: Parent) = f(x)

let mv: proc (x: Parent) {.nimcall.} = m
mv(Child())
callWith(m, Child())

# A `procCall` statement whose callee or argument is itself a call binds that
# call first (llms#593).
func plusOne(x: int): int = x + 1
proc show(x: int) = echo x

procCall getFn()()
procCall show(plusOne(1))
