
import tables

type
  HashSet*[T: Keyable] = object ## Hash-backed set of distinct values (implemented as `Table[T, bool]`).
    t: Table[T, bool]

func initHashSet*[T: Keyable](): HashSet[T] =
  ## Constructs an empty `HashSet`.
  HashSet[T](t: initTable[T, bool]())

func incl*[T: Keyable](s: var HashSet[T]; x: sink T) =
  ## Inserts `x` into `s`.
  s.t[x] = true

func excl*[T: Keyable](s: var HashSet[T]; x: T) =
  ## Removes `x` from `s` if present.
  s.t[x] = false

func clear*[T: Keyable](s: var HashSet[T]) =
  ## Removes every element from `s`.
  s.t.clear()

func contains*[T: Keyable](s: HashSet[T]; x: T): bool =
  ## True if `x` is in `s`.
  s.t.getOrDefault(x)

func containsOrIncl*[T: Keyable](s: var HashSet[T]; x: T): bool =
  ## True if `x` was already present; otherwise inserts it and returns false.
  result = contains(s, x)
  if not result:
    incl s, x

func missingOrExcl*[T: Keyable](s: var HashSet[T]; x: T): bool =
  ## Returns true if `x` was *not* in `s` (the element was missing).
  ## Otherwise removes `x` from `s` and returns false.
  result = not contains(s, x)
  if not result:
    excl s, x

iterator items*[T: Keyable](s: HashSet[T]): lent T =
  ## Yields each element currently stored in `s`.
  for k, v in pairs(s.t):
    if v: yield k

func len*[T: Keyable](s: HashSet[T]): int =
  ## Number of elements in the set.
  result = 0
  for k, v in pairs(s.t):
    if v: inc result

func `==`*[T: Keyable](a, b: HashSet[T]): bool =
  ## True if `a` and `b` have the same elements, however each was built.
  if a.len != b.len:
    return false
  for x in items(a):
    if x notin b:
      return false
  result = true

func intersection*[T: Keyable](a, b: HashSet[T]): HashSet[T] =
  ## Elements present in both `a` and `b`.
  result = initHashSet[T]()
  for x in items(a):
    if x in b:
      result.incl x

func incl*[T: Keyable](s: var HashSet[T]; other: HashSet[T]) =
  ## Union `other` into `s`.
  for x in items(other):
    s.incl x

func excl*[T: Keyable](s: var HashSet[T]; other: HashSet[T]) =
  ## Remove every element of `other` from `s`.
  for x in items(other):
    s.excl x

# ---------------------------- OrderedSet ---------------------------------

type
  OrderedSet*[T: Keyable] = object ## Hash-backed set that remembers insertion order (implemented as `OrderedTable[T, bool]`).
    t: OrderedTable[T, bool]

func initOrderedSet*[T: Keyable](): OrderedSet[T] =
  ## Constructs an empty `OrderedSet`.
  OrderedSet[T](t: initOrderedTable[T, bool]())

func incl*[T: Keyable](s: var OrderedSet[T]; x: sink T) =
  ## Inserts `x` at the end of `s`. An element that is already present keeps
  ## its position.
  s.t[x] = true

func toOrderedSet*[T: Keyable](keys: openArray[T]): OrderedSet[T] =
  ## Creates an ordered set of the elements of `keys`, in the order of their
  ## first occurrence.
  result = initOrderedSet[T]()
  for x in items(keys):
    result.incl x

func excl*[T: Keyable](s: var OrderedSet[T]; x: T) =
  ## Removes `x` from `s` if present. Keeps the order, so it takes linear time.
  s.t.del x

func clear*[T: Keyable](s: var OrderedSet[T]) =
  ## Removes every element from `s`.
  s.t.clear()

func contains*[T: Keyable](s: OrderedSet[T]; x: T): bool =
  ## True if `x` is in `s`.
  s.t.contains(x)

func containsOrIncl*[T: Keyable](s: var OrderedSet[T]; x: T): bool =
  ## True if `x` was already present; otherwise inserts it and returns false.
  result = contains(s, x)
  if not result:
    incl s, x

func missingOrExcl*[T: Keyable](s: var OrderedSet[T]; x: T): bool =
  ## Returns true if `x` was *not* in `s` (the element was missing).
  ## Otherwise removes `x` from `s` and returns false.
  result = not contains(s, x)
  if not result:
    excl s, x

func len*[T: Keyable](s: OrderedSet[T]): int {.inline.} =
  ## Number of elements in the set.
  s.t.len

iterator items*[T: Keyable](s: OrderedSet[T]): lent T =
  ## Yields the elements of `s` in insertion order.
  for k in keys(s.t):
    yield k

iterator pairs*[T: Keyable](s: OrderedSet[T]): (int, lent T) =
  ## Yields the elements of `s` in insertion order, with their positions.
  var i = 0
  for k in keys(s.t):
    yield (i, k)
    inc i

func incl*[T: Keyable](s: var OrderedSet[T]; other: OrderedSet[T]) =
  ## Inserts the elements of `other` into `s`, in the order of `other`.
  for x in items(other):
    s.incl x

func `==`*[T: Keyable](a, b: OrderedSet[T]): bool =
  ## Ordered equality: both the elements and their order must match.
  a.t == b.t

func `$`*[T: Keyable and Stringable](s: OrderedSet[T]): string =
  ## Renders `s` as `{a, b, c}`.
  result = "{"
  for x in items(s):
    if result.len > 1: result.add ", "
    result.add $x
  result.add "}"
