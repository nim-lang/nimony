# Two results of one routine may be a node and one of its parents: replacing the
# parent frees the other.
import deps/mnested

type
  Node = object
    name: string
    kids: seq[Node]
  RefNode = ref object
    kids: seq[RefNode]
  Alt = object
    case leaf: bool
    of true: v: int
    of false: sub: seq[Alt]
  Tup = tuple[name: string, kids: seq[Wrap]]
  Wrap = object
    t: Tup

proc graft(a, b: var Node) =
  a = Node(name: "new", kids: @[])
  b.name = "x"
proc graftRead(a: var Node; b: Node) =
  a = Node(name: b.name, kids: @[])

proc find(n: Node; name: string): var Node =
  for i in 0 ..< n.kids.len:
    if n.kids[i].name == name: return n.kids[i]
  result = find(n.kids[0], name)

proc twoDepths(n: Node; deep: bool): var Node =
  if deep: result = n.kids[0].kids[0]
  else: result = n.kids[0]

proc viaOther(n: Node; deep: bool): var Node = twoDepths(n.kids[0], deep)

proc recursive =
  var t = Node(name: "r", kids: @[])
  graft(find(t, "a"), find(t, "b"))

proc noRecursion =
  var t = Node(name: "r", kids: @[])
  graft(twoDepths(t, false), twoDepths(t, true))

proc nestedCall =
  var t = Node(name: "r", kids: @[])
  graft(viaOther(t, false), viaOther(t, true))

proc read =
  var t = Node(name: "r", kids: @[])
  graftRead(find(t, "a"), find(t, "b"))

proc importedRoutine =
  var t = Item(name: "r", kids: @[])
  swap(itemOrGrandchild(t, false), itemOrGrandchild(t, true))

proc nth(n: RefNode; depth: int): var RefNode =
  if depth > 0: result = nth(n.kids[0], depth-1)
  else: result = n.kids[0]

proc cut(a, b: var RefNode) = a = RefNode(kids: @[])

proc throughRef =
  var n = RefNode(kids: @[])
  cut(nth(n, 0), nth(n, 1))

proc altAt(a: Alt; deep: bool): var Alt =
  case a.leaf
  of true: result = a
  of false:
    if deep: result = altAt(a.sub[0], false)
    else: result = a.sub[0]
proc replaceAlt(a, b: var Alt) = a = Alt(leaf: true, v: 1)

proc variant =
  var a = Alt(leaf: true, v: 1)
  replaceAlt(altAt(a, true), altAt(a, false))

proc tupAt(w: Tup; deep: bool): var Tup =
  if deep: result = tupAt(w.kids[0].t, false)
  else: result = w.kids[0].t
proc replaceTup(a, b: var Tup) = a = (name: "", kids: @[])

proc structural =
  var t: Tup = (name: "", kids: @[])
  replaceTup(tupAt(t, true), tupAt(t, false))

recursive()
noRecursion()
nestedCall()
read()
importedRoutine()
throughRef()
variant()
structural()
