# A template that passes its `varargs` parameter on to another template.
import std/syncio

# All arguments arrive, as in the direct call.
template useAll(v: untyped; xs: varargs[int]) =
  for x in unpack():
    v = v + 5
    write stdout, x
    write stdout, " "
template useAllW(v: untyped; xs: varargs[int]) = useAll(v, xs)
template useAllN(v: untyped; xs: varargs[int]) = useAll(xs = xs, v = v)
template useAllU(v: untyped; xs: varargs[int]) {.untyped.} = useAll(v, xs)

proc testAll =
  var a = 1
  var b = 2
  useAll(a, a, b, a); echo a
  a = 1
  useAllW(a, a, b, a); echo a
  a = 1
  useAllU(a, a, b, a); echo a
  a = 1
  useAllN(a, a); echo a
testAll()

# The loop variable stands for the argument itself.
template setAll(xs: varargs[string]) =
  for x in unpack():
    x = "a new string that is too long for the short string layout"
template setAllW(xs: varargs[string]) = setAll(xs)
proc testSet =
  var s = "an old string that is too long for the short string layout"
  setAllW(s)
  echo s
testSet()

template setOther(v: untyped; xs: varargs[string]) =
  for x in unpack():
    v = "a new string that is too long for the short string layout"
    echo x
template setOtherW(v: untyped; xs: varargs[string]) = setOther(v, xs)
proc testOther =
  var s = "an old string that is too long for the short string layout"
  s.add "!"
  setOtherW(s, s)
testOther()

# Named arguments and a skipped default.
template named(a: untyped; k = 5; xs: varargs[int]) =
  for x in unpack(): echo x, " ", k
named(1, xs = 3)
template namedW(xs: varargs[int]) = named(xs = 9, a = xs)
namedW(1)

# The conversion of the inner slot applies to each argument.
proc tag[T](x: T): string = "tag"
template tagged(xs: varargs[string, tag]) =
  for x in unpack(): echo x
template taggedW(xs: varargs[int]) {.untyped.} = tagged(xs)
tagged(3, 4)
taggedW(3, 4)
proc quoted(x: int): string = "<" & $x & ">"
template quote(xs: varargs[string, quoted]) =
  for x in unpack(): echo x
template quoteW(xs: varargs[int]) {.untyped.} = quote(xs)
quoteW(3, 4)

# The wrapper knows the type of the inner template's result.
type
  Kind = enum kindA, kindB
  Point = object
    x: int
  Node = ref object
    v: int
template point(p: Point; xs: varargs[int]): Point = p
template pointX(p: Point; xs: varargs[int]): int = point(p, xs).x
echo pointX(Point(x: 2), 1)
template name(s: string; xs: varargs[untyped]): string = s
template nameW(s: string; xs: varargs[int]) =
  var t = name(s, xs)
  t.add "!"
  echo t
nameW("ab", 1)
template pick(k: Kind; xs: varargs[int]): Kind = k
template pickW(xs: varargs[int]) =
  case pick(kindB, xs)
  of kindA: echo "a"
  of kindB: echo "b"
pickW(1)
template node(v: int; xs: varargs[int]): Node = Node(v: v)
template nodeW(xs: varargs[int]) =
  let n = node(4, xs)
  n.v = 6
  echo n.v
nodeW(1)
template pair(xs: varargs[int]): (int, string) = (1, "a")
template pairW(xs: varargs[int]) =
  let (a, b) = pair(xs)
  echo a, b
pairW(1)
template val(x: int; xs: varargs[int]): int = x
template valW(xs: varargs[int]) =
  let k = val(7, xs)
  proc loc(): int = k
  echo loc()
valW(1)

# `echo` is such a template too.
template show(name: untyped; args: varargs[string]) = echo name, args
show("n", "a")
show("n", "a", "b")
