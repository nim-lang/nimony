# A call or a global that a `func` must not use is reported also when a part of
# it is the value of an `if` or `case` expression (issue #3834).
type
  Box = object
    next: int
    arr: array[3, int]
    tup: (int, int)
  Node = ref object
    next: int
    box: Box

var g = Box(next: 1)

proc box(): Box = Box(next: 2)
proc node(): Node = Node(next: 2)
proc tup(): (int, int) = (1, 2)
proc list(): seq[int] = @[1]
proc arr(): array[3, int] = [1, 2, 3]
proc text(): cstring = cstring"abc"

func field(i: int): int =
  result = if i == 0: 0 else: box().next
func fieldArr(i: int): int =
  result = if i == 0: 0 else: box().arr[1]
func fieldTup(i: int): int =
  result = if i == 0: 0 else: box().tup[0]
func refField(i: int): int =
  result = if i == 0: 0 else: node().next
func refFieldField(i: int): int =
  result = if i == 0: 0 else: node().box.next
func tupleItem(i: int): int =
  result = if i == 0: 0 else: tup()[1]
func seqItem(i: int): int =
  result = if i == 0: 0 else: list()[0]
func arrayItem(i: int): int =
  result = if i == 0: 0 else: arr()[2]
func cstringItem(i: int): char =
  result = if i == 0: 'a' else: text()[1]
func globalField(i: int): int =
  result = if i == 0: 0 else: g.next
func globalItem(i: int): int =
  result = if i == 0: 0 else: g.arr[1]

type Kind = enum ka, kb

func inCase(k: Kind): int =
  result = case k
    of ka: 0
    of kb: box().next

discard field(1)
