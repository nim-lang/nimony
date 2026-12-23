import std/syncio

type Reader = object
  p, eof: int

template useCpuRegisters(body: untyped) {.untyped.} =
  var p {.inject.} = r.p
  let eof {.inject.} = r.eof
  body
  r.p = p # store back

proc doReader(r: var Reader) =
  useCpuRegisters:
    while p < eof:
      echo p + 1
      inc p
  echo "final p: ", r.p

block:
  var r = Reader(p: 0, eof: 5)
  doReader(r)

# bug #1305

proc bar(x: int) = echo 1234

template foo(rune: untyped): untyped {.untyped.} =
  rune(12)

proc bar(x: string) =
  foo(bar)

bar("123")

# `x.each` is `each(x)`: the `untyped` parameter gets `x` unchecked
iterator split(s: string): string = yield "iter"
func split(s: string): seq[string] = @["proc"]
template each(x: untyped) =
  for y in x: echo y
each("a b".split)
"a b".split.each
template `each=`(x: untyped; v: int) =
  for y in x: echo y, v
"a b".split.each = 1

# constructors over a template parameter get their type at expansion

template tupOf(x: untyped): untyped = (x, x)
template namedOf(x: untyped): untyped = (a: x, b: 1)
template typedOf(x: typed): untyped = (x, x)
template arrOf(x: untyped): untyped = [x, x]
template setOf(x: untyped): untyped = {x, 'b'}
template mixedOf(x: untyped): untyped = ("k", x, [1, 2])

proc constructors =
  var t = tupOf(2)
  let n = namedOf("s")
  let ty = typedOf(2.5)
  let a = arrOf("e")
  let m = mixedOf(3)
  echo t[0], " ", n.a, n.b, " ", ty[1], " ", a[1], " ", card(setOf('a')), " ", m[0], m[1], m[2][1]

constructors()
var topTup = tupOf(@[1, 2])
echo topTup[1].len

# a `cast` of a template parameter is checked when the template expands
template castU(x: untyped): int = cast[int](x)
template castT(x: typed): int = cast[int](x)
var c32 = 1'u32
echo castU(c32), castT(c32)

# a keyed array constructor keeps its keys until the template expands
template arrFrom(k: untyped): untyped = [k: 1, 6: 2]
template arrKeyed(v: untyped): untyped = [3: v, 4: v]
let ak = arrFrom(5)
let av = arrKeyed('v')
echo ak.len, low(ak), ak[6], " ", low(av), av[4]

# A `typed` parameter is a statement where the template uses it as one: its
# type is not known before the expansion, so the discard rule waits for it.

proc keep(x: int): string {.discardable.} =
  echo "keep ", x
  result = "k"

template between(body: typed) =
  echo "before"
  body
  echo "after"

template onlyIf(c: bool; body: typed) =
  if c: body

template onlyCase(s: string; body: typed): untyped =
  case s
  of "a": body

template twice(body: typed): typed =
  for i in 0..1: body

proc typedInGeneric[T](x: T): T =
  result = x
  between: keep 1
  onlyIf(true, echo "generic")

between:
  echo "in 1"
  echo "in 2"
onlyIf(true, keep 2)
onlyIf(false, echo "no")
onlyCase("a", echo "case")
onlyCase("b", echo "no")
twice(echo "twice")
echo typedInGeneric(3)
echo typedInGeneric("s")
