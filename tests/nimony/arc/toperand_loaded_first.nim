## `show(s[0], clear(s))`: the address of `s[0]` is computed first, so its value has
## to be loaded before `clear` frees the memory, whatever the order of evaluation is.

import std / [assertions, tables]

type
  Kind = enum kA, kB, kC
  Id = distinct int
  Small = object
    x, y: int32
    k: Kind
  Named = object
    name: string
    n: int
  Pair = object
    a, b: int

proc clear[T](s: var seq[T]; x: T): int =
  ## Frees the elements and takes a block of the same size.
  result = s.len
  s = @[]
  var other = @[x, x, x, x]
  assert other.len == 4

proc same[T: Equatable](a, b: T; n: int): bool = a == b and n == 4

proc ints(): seq[int] = @[42, 2, 3, 4]

proc arguments =
  var s = ints()
  assert same(s[0], 42, clear(s, 777))
  s = ints()
  assert same(s[1] + 1, 3, clear(s, 777))
  var f = @[1.5, 2.5, 3.5, 4.5]
  assert same(f[1], 2.5, clear(f, 7.5))
  var k = @[kA, kB, kC, kB]
  assert same(k[1], kB, clear(k, kC))
  var named = @[Named(name: "a", n: 42), Named(), Named(), Named()]
  assert same(named[0].n, 42, clear(named, Named(n: 777)))

proc isId(a: Id; b, n: int): bool = int(a) == b and n == 4
proc isSmall(a: Small; b: int32; n: int): bool = a.x == b and a.k == kB and n == 4
proc hasB(a: set[Kind]; n: int): bool = kB in a and n == 4

proc otherTypes =
  var d = @[Id(42), Id(2), Id(3), Id(4)]
  assert isId(d[0], 42, clear(d, Id(777)))
  let small = Small(x: 42, y: 1, k: kB)
  var p = @[small, small, small, small]
  assert isSmall(p[0], 42, clear(p, Small(x: 777, k: kC)))
  var e = @[{kB}, {kB}, {kB}, {kB}]
  assert hasB(e[0], clear(e, {kC}))

proc operators =
  var s = ints()
  assert s[0] + clear(s, 777) == 46
  s = ints()
  assert s[3] == clear(s, 777)
  s = ints()
  assert not (s[3] < clear(s, 777))
  var b = @[true, false, false, false]
  assert not (b[0] xor clear(b, false) == 4)

proc constructors =
  var s = ints()
  let t = (s[0], clear(s, 777))
  assert t[0] == 42 and t[1] == 4
  s = ints()
  let a = [s[0], clear(s, 777)]
  assert a[0] == 42 and a[1] == 4
  s = ints()
  let o = Pair(a: s[0], b: clear(s, 777))
  assert o.a == 42 and o.b == 4

proc branches(c: bool) =
  var s = ints()
  assert same(s[0], 42, if c: clear(s, 777) else: 4)

proc wipe(t: var Table[string, int]): int =
  t = initTable[string, int]()
  t["b"] = 777
  result = 4

proc lookups =
  var t = initTable[string, int]()
  t["a"] = 42
  assert same(t.getOrQuit("a"), 42, wipe(t))

# What is not loaded: an operand that arrives by address or owns something.

proc four(): int = 4
proc second(p: Pair; n: int): lent int = p.b
proc isText(a: string; n: int): bool = a == "abcdefghijklmnopqrstuvwxyz" and n == 4

proc addresses =
  var p = @[Pair(a: 1, b: 42)]
  assert second(p[0], four()) == 42
  p[0].b = 43
  assert second(p[0], four()) == 43
  var s = @["abcdefghijklmnopqrstuvwxyz"]
  assert isText(s[0], four())
  let t = (s[0], four())
  assert t[0] == s[0]

type
  Shape = object
    case round: bool
    of true: radius: int
    of false: width, height: int
  Handle = object
    fd: int

proc `=destroy`(h: Handle) = discard
proc `=wasMoved`(h: var Handle) = h.fd = 0
proc `=copy`(dest: var Handle; src: Handle) {.error.}

proc isHandle(h: Handle; fd, n: int): bool = h.fd == fd and n == 4

proc hooks =
  # not loaded, as it cannot be copied
  var s = @[Handle(fd: 42)]
  assert isHandle(s[0], 42, four())

proc isRound(s: Shape; radius, n: int): bool =
  result = s.round and s.radius == radius and n == 4

proc variants =
  let circle = Shape(round: true, radius: 42)
  var s = @[circle, circle, circle, circle]
  assert isRound(s[0], 42, clear(s, Shape(round: false, width: 777, height: 777)))

arguments()
otherTypes()
operators()
constructors()
branches(true)
branches(false)
lookups()
addresses()
hooks()
variants()
