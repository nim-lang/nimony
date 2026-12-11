import std / [syncio]

# Proc inside untyped template with inject:
template defineSayHello() {.untyped.} =
  proc sayHello(name: string) {.inject.} =
    echo "hello " & name

defineSayHello()
sayHello("world")

# Proc with return type inside untyped template:
template defineAdder() {.untyped.} =
  func adder(a, b: int): int {.inject.} =
    result = a + b

defineAdder()
echo adder(3, 4)

# Proc using gensym (default) used inside the same template body:
template useLocalProc(x: int) {.untyped.} =
  func helper(a: int): int =
    result = a * 2
  echo helper(x)

useLocalProc(5)

# Nested template inside untyped template:
template defineOps() {.untyped.} =
  func double(x: int): int {.inject.} =
    result = x * 2
  template quadruple(x: int): int {.untyped, inject.} =
    double(double(x))

defineOps()
echo double(5)
echo quadruple(3)

# Proc literals declare no name (#338); the first template is never used:
template unusedLiteral(n: int) {.untyped.} =
  let f = proc (): int = n

template procLiteral(n: int) {.untyped.} =
  let f = func (a: int): int = a + n
  echo f(1)

procLiteral(3)

# A parameter typed by its default value:
template defaultParam() {.untyped.} =
  proc withDefault(w = 3) = echo w
  withDefault()

defaultParam()

# A template parameter without a type is `untyped`:
template typelessParam() {.untyped.} =
  template inner(x) = echo x
  inner(3)

typelessParam()

# Enum fields, which never spell their type:
template defineEnum() {.untyped.} =
  type E = enum
    a = 3
    b
  echo ord(b), " ", a

defineEnum()

template namedEnum(nm: untyped) {.untyped.} =
  type nm = enum
    a4, b4
  echo b4

namedEnum(`Q R`)

# A proc parameter typed by `using`:
using ux: int
template usingParam() {.untyped.} =
  proc withUsing(ux) = echo ux
  withUsing(5)

usingParam()
