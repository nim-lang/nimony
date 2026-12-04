import std / syncio

type
  Tree* = ref object
    v: int
  NodeObj* = object
    v: int
  Node* = ref NodeObj

func newTree*(v: int): Tree = Tree(v: v)
func newNode*(v: int): Node = Node(v: v)
proc write*(f: File; t: Tree) = write f, "tree " & $t.v
proc write*(f: File; n: Node) = write f, "node " & $n.v
func weight*(t: Tree): int = t.v * 10
