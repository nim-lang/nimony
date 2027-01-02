# A `void` argument is semchecked before the expansion. A template that uses it
# more than once must give every copy its own declarations.

import std/[assertions, syncio]

template twice(body: void) =
  block:
    body
  block:
    body

template choose(cond: bool; body: void) =
  if cond:
    body
  else:
    body

template fourTimes(body: void) =
  twice:
    twice:
      body

# at module level, where `y` is a global:
var n = 0
twice:
  let y = n
  n = y + 1
echo n

fourTimes:
  let y = n
  n = y + 1
echo n

choose n > 100:
  let y = n
  n = y + 10
echo n

# every kind of declaration:
twice:
  type
    Node = ref object
      next: Node
      val: int
    Color = enum red, green
  const step = 2
  proc addTo(x: var int; by: int) =
    if by > 0:
      inc x
      addTo x, by - 1
  let node = Node(val: step, next: Node(val: ord(green)))
  addTo n, node.val + node.next.val
  for i in 0..<3:
    if i == 1: continue
    inc n
  block search:
    while true:
      break search
echo n

proc inProc(): int =
  result = 0
  fourTimes:
    let y = result
    var s = "a"
    s.add $y
    result = y + s.len
  choose result > 0:
    let (a, b) = (result, 1)
    return a + b

echo inProc()

proc inGeneric[T](x: T): seq[T] =
  result = @[]
  twice:
    let y = x
    result.add y

echo inGeneric("g").len + inGeneric(3).len

# A variable of a block that lands in a scope is a local of that scope: it is
# initialized when control gets there, and destroyed at the end of the scope.
type
  Res = object
    id: int

proc `=destroy`(r: Res) =
  if r.id != 0: echo "destroy ", r.id

proc `=wasMoved`(r: var Res) =
  r.id = 0

proc `=copy`(dest: var Res; src: Res) {.error.}

template thrice(body: void) =
  for i in 0..<3:
    body

var id = 7
thrice:
  let r = Res(id: id)
  inc id
  echo "made ", r.id

template pass(body: void) =
  body

template passTwice(body: void) =
  pass:
    body
  pass:
    body

# not in a scope, so still a global:
pass:
  let g = id
  proc useG(): int = g
  echo useG()

passTwice:
  let g = id
  proc useG(): int = g
  inc id
  echo useG()
