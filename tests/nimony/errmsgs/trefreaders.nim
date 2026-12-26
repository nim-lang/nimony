# A `func` may read behind a `ref`. What is known about a call to one lasts
# until the next barrier: the node can change although no write names it.
{.feature: "assumeSync".}

type
  Digit = range[0..9]
  Node = ref object
    n: int
  Holder = object
    node: Node
  Plain = object
    a, b: int

func use(d: Digit): int = int(d)

func count(x: Node): int =
  var k = x.n
  result = k

func held(h: Holder): int =
  var k = h.node.n
  result = k

func total(s: seq[Node]): int =
  result = 0
  for x in items(s): result = result + x.n

func pointee(p: ptr int): int =
  var k = p[]
  result = k

func sum(p: Plain): int =
  var k = p.a
  result = k + p.b

func total(s: seq[int]): int =
  result = 0
  for x in items(s): result = result + x

proc bump(x: Node) = x.n = 100
proc log() = discard

proc viaCall(r: Node): int =
  result = 0
  if count(r) >= 0 and count(r) < 10:
    bump(r)
    result = use(count(r))

proc viaOtherName(r, q: Node): int =
  result = 0
  if count(r) >= 0 and count(r) < 10:
    q.n = 100
    result = use(count(r))

proc viaField(h: Holder; q: Node): int =
  result = 0
  if held(h) >= 0 and held(h) < 10:
    bump(q)
    result = use(held(h))

proc viaElement(s: seq[Node]; q: Node): int =
  result = 0
  if total(s) >= 0 and total(s) < 10:
    bump(q)
    result = use(total(s))

proc viaPointer(p: ptr int): int =
  result = 0
  if pointee(p) >= 0 and pointee(p) < 10:
    log()
    result = use(pointee(p))

proc inLoop(r: Node): int =
  result = 0
  if count(r) >= 0 and count(r) < 10:
    for i in 0 ..< 3:
      result = result + use(count(r))
      bump(r)

proc fine(r: Node; p: Plain; s: seq[int]; t: string): int =
  result = 0
  if count(r) >= 0 and count(r) < 10:
    result = use(count(r))     # no barrier in between
    let n = count(r)
    bump(r)
    result = result + use(n)   # an owned copy keeps the fact
  if sum(p) >= 0 and sum(p) < 10:
    log()
    result = result + use(sum(p))
  if total(s) >= 0 and total(s) < 10:
    log()
    result = result + use(total(s)) # `s` owns its elements
  if t.len >= 0 and t.len < 10:
    log()
    result = result + use(t.len)

let a = Node(n: 1)
var x = 1
discard viaCall(a) + viaOtherName(a, a) + viaField(Holder(node: a), a)
discard viaElement(@[a], a) + viaPointer(addr x) + inLoop(a)
discard fine(a, Plain(a: 1, b: 2), @[1], "abc")
