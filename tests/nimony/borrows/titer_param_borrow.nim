# The call of an inline iterator lasts as long as the loop: what it reads
# through the caller's storage cannot be changed by the loop body, whatever the
# iterator yields (#3425, #3821).

iterator each(s: seq[int]): int =
  for i in 0 ..< s.len:
    yield s[i]

iterator zipSum(a, b: seq[int]): int =
  for i in 0 ..< a.len:
    if i < b.len: yield a[i] + b[i]

type
  Holder = object
    s: seq[int]
    other: int
  Node = ref object
    s: seq[int]

proc variable =
  var s = @[1, 2, 3]
  for x in each(s):
    s = @[9]

proc secondArg =
  var a = @[1, 2, 3]
  var b = @[0, 0, 0]
  for x in zipSum(a, b):
    b = @[1]

proc field =
  var h = Holder(s: @[1, 2, 3])
  for x in each(h.s):
    h.other = x # a sibling
    h.s = @[7]

proc growsOwner =
  var hs = @[@[1, 2, 3]]
  var k = 0
  for x in each(hs[k]):
    hs.add @[x]

proc throughRef(n, other: Node) =
  for x in each(n.s):
    other.s.add x

variable()
secondArg()
field()
growsOwner()
throughRef(Node(), Node())
