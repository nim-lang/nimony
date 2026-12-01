import std/assertions

type Foo = object
  val: int

converter toFoo(x: int): Foo = Foo(val: x)

proc bar(x: Foo) = discard

bar(123)
let foo: Foo = 123

type R = ref object
  v: int

converter toR(x: int): R = R(v: x)

proc show(r: R): int = r.v

assert show(7) == 7
let r: R = 8
assert r.v == 8

type
  O = object
    w: int
  RO = ref O

converter toRO(x: int): RO = RO(w: x)

proc showRO(r: RO): int = r.w

assert showRO(5) == 5

type P = ptr object
  v: int

converter toP(x: int): P = cast[P](x)

proc address(p: P): int = cast[int](p)

assert address(64) == 64
