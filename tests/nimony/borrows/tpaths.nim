# Locations that are apart stay usable together, behind a `ref` too.
import std/[assertions, syncio]

type
  Leaf = object
    x, y: string
  Tree = object
    name, note: string
    kids: seq[Tree]
  Owner = ref object
    leaves: seq[Leaf]
    names: seq[string]
    tree: Tree

proc exchange(a, b: var string) = swap a, b

proc append(s: var seq[string]; x: string) = s.add x

proc main =
  var o = Owner(
    leaves: @[Leaf(x: "a", y: "b"), Leaf(x: "c", y: "d")],
    names: @["one"],
    tree: Tree(name: "root", note: "n", kids: @[Tree(name: "k0"), Tree(name: "k1", note: "m")]))
  # two results of one routine: the same leaf or two apart
  exchange o.leaves[0].x, o.leaves[1].y
  echo o.leaves[0].x, " ", o.leaves[1].y
  exchange o.tree.kids[0].name, o.tree.kids[1].note
  echo o.tree.kids[0].name, " ", o.tree.kids[1].note

  # a sibling of what the view was made from
  let v = toOpenArray(o.leaves)
  append o.names, "two"
  o.names.add "three"
  assert v.len == 2
  echo v[1].x, " ", o.names.len

  # the view ended with the block
  block:
    let w = toOpenArray(o.names)
    echo w[0]
  o.names.add "four"
  echo o.names[3]

  # what a routine ensures holds behind a pointer as well
  if o.names.len > 0:
    o.names[0] = "uno"
    echo o.names[0]

main()
