# The storage a view or a `var` argument refers to is freed under it.
type
  Kind = enum kLeaf, kList
  Item = object
    case kind: Kind
    of kLeaf: name: string
    of kList: subs: seq[Item]
  Box = object
    first: Item
    items: seq[Item]
  Owner = ref object
    names: seq[string]
  Raw = object
    names: seq[string]

proc append(s: var seq[string]) = s.add "x"
proc use(s: openArray[string]) = discard

proc nth(b: var Box; i: int): var Item =
  if i < b.items.len: result = b.items[i]
  else: result = b.first

proc both(a: var Item; b: var seq[Item]) =
  a = Item(kind: kLeaf, name: "")
  b.add Item(kind: kLeaf, name: "x")

proc throughRef(o: Owner) =
  let v = toOpenArray(o.names)
  append o.names
  use v

proc throughRefMethod(o: Owner) =
  let v = toOpenArray(o.names)
  o.names.add "x"
  use v

proc throughPtr(o: ptr Raw) =
  let v = toOpenArray(o.names)
  append o.names
  use v

proc resultOrField(b: var Box) =
  # `nth` may return `b.first`
  if nth(b, 1).kind == kList:
    both b.first, nth(b, 1).subs
