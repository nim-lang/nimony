# Two results of one routine that lie next to each other, in a type that can hold
# itself: a node does not lie within its sibling.
import std/[syncio, deques, tables]
import deps/mnested

type
  Node = object
    name: string
    kids: seq[Node]
  Tree = ref object
    val: int
    left, right: nil Tree
  Pair = object
    k: string
    v: Node

proc node(name: string; kids: sink seq[Node] = @[]): Node = Node(name: name, kids: kids)

proc graft(a, b: var Node) =
  a = node("new")
  echo a.name, " ", b.name

proc kid(n: Node; i: int): var Node = n.kids[i]
proc lastKid(n: Node): var Node = kid(n, n.kids.len-1)

proc firstOr(n: Node; name: string): var Node =
  # a search, but of one level
  for i in 0 ..< n.kids.len:
    if n.kids[i].name == name: return n.kids[i]
  result = kid(n, 0)

proc side(t: Tree; left: bool): var nil Tree =
  if left: result = t.left
  else: result = t.right

proc find(n: Node; name: string): var Node =
  for i in 0 ..< n.kids.len:
    if n.kids[i].name == name: return n.kids[i]
  result = find(n.kids[0], name)

proc findName(n: Node; name: string): var string =
  for i in 0 ..< n.kids.len:
    if n.kids[i].name == name: return n.kids[i].name
  result = findName(n.kids[0], name)

proc both(a, b: var string) =
  a.add "!"
  b.add "?"

proc main =
  var t = node("root", @[node("a", @[node("b")]), node("c"), node("d"), node("e")])
  swap(t.kids[0], t.kids[1])
  graft(t.kids[0], t.kids[2])
  graft(kid(t, 0), kid(t, 1))
  graft(firstOr(t, "d"), firstOr(t, "e"))
  # a string holds no node: the write leaves the tree as it is
  echo lastKid(t).name

  var tree = Tree(val: 1, left: Tree(val: 2), right: Tree(val: 3))
  swap(side(tree, true), side(tree, false))
  let l = tree.left
  if l != nil: echo l.val

  var pairs = @[Pair(k: "x", v: node("x")), Pair(k: "y", v: node("y"))]
  swap(pairs[0], pairs[1])
  both(findName(t, "new"), findName(t, "e"))
  echo t.kids[0].name

type
  Queue = object
    name: string
    kids: Deque[Queue]
  Dir = object
    name: string
    kids: Table[string, Dir]

proc containers =
  var q = Queue(name: "q", kids: initDeque[Queue]())
  q.kids.addLast Queue(name: "q1", kids: initDeque[Queue]())
  q.kids.addLast Queue(name: "q2", kids: initDeque[Queue]())
  if q.kids.len > 1:
    swap(q.kids[0], q.kids[1])
    echo q.kids[0].name
  var d = Dir(name: "d", kids: initTable[string, Dir]())
  d.kids["a"] = Dir(name: "d1", kids: initTable[string, Dir]())
  d.kids["b"] = Dir(name: "d2", kids: initTable[string, Dir]())
  try:
    swap(d.kids["a"], d.kids["b"])
    echo d.kids["a"].name
  except:
    echo "missing key"

proc imported =
  var t = Item(name: "r", kids: @[Item(name: "i1", kids: @[]), Item(name: "i2", kids: @[])])
  swap(item(t, 0), item(t, 1))
  echo t.kids[0].name

main()
containers()
imported()
