# What a call derives from its first argument is a location of it like any
# other: a `var T` result, and what a returned view refers to.

type
  O = object
    s: seq[int]
    names: seq[string]
  Node = object
    name: string
    kids: seq[Node]
  Tree = object
    root: Node
    spare: seq[Node]
  View = object
    data: openArray[string]

proc theSeq(o: O): var seq[int] = o.s
proc elem(o: O): var int = o.s[0]
proc allNames(o: O): var seq[string] = o.names
proc view(o: O): View = View(data: toOpenArray(o.names))
proc spareNode(t: Tree): var Node = t.spare[0]
proc grow(x: var seq[int]; y: var int) =
  x.add 1
  y = 42
proc push(x: var seq[string]; y: string) = x.add y
proc replace(x: var string; y: string) = x = y
proc refill(a: var Node; b: string) = a = Node(name: b, kids: @[])

proc twoResults =
  var o = O(s: @[7])
  grow(theSeq(o), elem(o))
  grow(theSeq(o), o.s[0])

proc resultAndRead =
  var o = O(names: @["a"])
  push(allNames(o), o.names[0])

proc sameElement =
  var s = @["a", "b"]
  replace s[0], s[0]

proc nested =
  var t = Tree(root: Node(name: "r", kids: @[Node(name: "a", kids: @[])]))
  refill t.root.kids[0], t.root.kids[0].name
  # `spareNode` may return any node of `t`, as far as its caller knows
  refill t.root, spareNode(t).name

proc heldView =
  var o = O(names: @["a"])
  for x in view(o).data: o.names.add x

twoResults()
resultAndRead()
sameElement()
nested()
heldView()
