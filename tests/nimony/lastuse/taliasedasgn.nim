# `x = y` destroys the old value of `x`: `y` must not be read after that when
# it can be another name for `x` (#3675).
{.feature: "assumeSync".}
import std/syncio

type
  Obj = object
    name: string
  Node = ref object
    name: string
    next: Node

proc heap(i: int): string = "a string that lives on the heap " & $i

var saved = heap(1)
var obj = Obj(name: heap(2))
var root = Node(name: "root", next: Node(name: heap(3)))

# copies
proc fromVar(s: var string) = saved = s
proc fromParam(s: string) = saved = s
proc toVar(s: var string) = s = saved
proc fieldFromParam(o: Obj) = obj.name = o.name
proc fromInner(n: var Node) = root = n

# right-hand sides that construct a value
proc callFromVar(s: var string) = saved = s & "!"
proc callFromParam(s: string) = saved = s & "?"
proc callToVar(s: var string) = s = saved & "."
proc get(): string {.noinline.} = saved & ";"
proc barrierToVar(s: var string) = s = get()
proc construct(s: string) = obj = Obj(name: s)

fromVar(saved)
echo saved
fromParam(saved)
echo saved
toVar(saved)
echo saved
fieldFromParam(obj)
echo obj.name
fromInner(root.next)
echo root.name

callFromVar(saved)
echo saved
callFromParam(saved)
echo saved
callToVar(saved)
echo saved
barrierToVar(saved)
echo saved
construct(obj.name)
echo obj.name

proc pointers() =
  var s = heap(4)
  let p = addr s
  s = p[]
  echo s
  p[] = s
  echo s
  s = p[] & "!"
  echo s

pointers()

proc items() =
  var a = [heap(5), heap(6)]
  for x in mitems(a):
    x = a[0]
  echo a[0], " ", a[1]

items()

type Tree = object
  name: string
  kids: seq[Tree]

proc leaf(i: int): Tree = Tree(name: heap(i), kids: @[])

proc insideElement() =
  var a = @[Tree(name: "top", kids: @[leaf(7), leaf(8)])]
  let p = addr a[0].kids
  a = p[]                   # `a` owns what `p` points to
  echo a.len, " ", a[0].name, " ", a[1].name

insideElement()

proc viaCursor() =
  var head = Node(name: "head", next: Node(name: heap(9)))
  let c {.cursor.} = head.next
  head = c                  # `head` keeps what `c` borrows alive
  echo head.name

viaCursor()

proc fill(s: var seq[int]; x: var int) =
  s = @[x, x]               # `x` can be an element of `s`

proc viaElement() =
  var s = @[11, 12, 13]
  let p = addr s
  fill(p[], s[2])
  echo s[0], " ", s[1], " ", s.len

viaElement()
