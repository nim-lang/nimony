import std/syncio

# llms#1085: a `ref` object constructor in a `.nodestroy` routine
type
  Node = ref object
    x: int
    name: string
    next: nil Node
  Kinded = ref object
    case k: bool
    of true: s: string
    of false: i: int
  Tracked = object
    id: int
  Holder = ref object
    t: Tracked

proc `=wasMoved`(t: var Tracked) = t.id = 0
proc `=destroy`(t: Tracked) =
  if t.id != 0: echo "destroy ", t.id

proc build(name: sink string): Node {.nodestroy.} =
  result = Node(x: 1, name: name, next: Node(x: 2))

proc inConditions(): int {.nodestroy.} =
  result = 0
  var i = 0
  while Node(x: i).x < 4:
    if i == 2 or Node(x: 10).x == 3:
      result = result + Node(x: 100).x
    else:
      result = result + Node(x: i).x
    inc i

proc mayFail(): int {.nodestroy, raises.} =
  let n = Node(x: 5)
  result = n.x

proc kinded(b: bool): Kinded {.nodestroy.} = Kinded(k: b)

proc drop(): int {.nodestroy.} = # the `ref` is leaked, no hook runs
  let h = Holder(t: Tracked(id: 1))
  result = h.t.id

proc give(): Holder {.nodestroy.} = Holder(t: Tracked(id: 2))

# the same for the temp of a constructor passed to an explicit hook call
type Wrapper = object
  s: string

proc assign(d: var Wrapper; a: string) {.nodestroy.} =
  `=copy`(d, Wrapper(s: a))

proc main() =
  let n = build("a string that is long enough for the heap")
  let next = n.next
  echo n.x, " ", n.name, " ", (if next != nil: next.x else: 0)
  echo inConditions()
  try: echo mayFail()
  except: echo "failed"
  echo kinded(true).k, " ", kinded(false).k
  echo drop()
  block:
    let h = give()
    echo h.t.id
  var w = Wrapper(s: "old")
  assign(w, "new")
  echo w.s

main()
