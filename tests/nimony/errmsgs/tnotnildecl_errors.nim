# What a declaration does not prove about nil.
{.feature: "staticContracts".}

type
  Node = ref object
    v: int
  Holder = object
    n: nil Node

proc need(n: Node) = discard n.v

proc maybe(y: nil Node) =
  let x: nil Node = y
  need x                       # `y` may be nil

proc fresh() =
  let x: nil Node = Node(v: 2) # asks for nil if the allocation fails
  need x

proc overwritten(y: Node) =
  var x: nil Node = y
  x = nil
  need x

proc slot(h: var Holder): var nil Node = h.n

proc throughVar(h: var Holder) =
  need slot(h)                 # the address is not nil, the value may be

proc inLoop(y: Node) =
  var x: nil Node = y
  for i in 0 ..< 2:
    need x                     # nil in the second round
    x = nil

maybe nil
fresh()
overwritten Node(v: 1)
var h = Holder(n: nil)
throughVar h
inLoop Node(v: 1)
