import std/syncio

# The program that evaluates a `const` (`exprexec`) is checked beside the
# declarations the evaluated code uses. The names that program introduces
# itself must not be ones the user's code can declare too, and `std/writenif`'s
# routines, which it calls, must not be taken over by the user's routines of
# the same name. (A container's `len` and `[]` are resolved where the
# program is checked, on purpose: any collection that has them works.)

type E = enum dest, other   # `dest` was the serializer's parameter

func pair(): array[2, E] = [other, dest]

func setup(p: string) = discard
func teardown() = discard
func writeNifInt(x: int) = discard
func writeNifParLe(tag: string) = discard

func nums(): (int, int) =
  setup("x")
  teardown()
  writeNifInt(3)
  writeNifParLe("x")
  (1, 2)

const
  ce = pair()
  cn = nums()

echo ce[0], " ", ce[1]
echo cn[0], " ", cn[1]

# A field shares its symbol with the module's first local of the same name. The
# field a constructor or a `.` names is not that local (#1130 of
# nimony-bugs-llms).
type
  Rec = object
    built, read: int
  Node = ref object
    boxed: int

proc unrelated(built, read, boxed: int): int = built + read + boxed

proc construct(): Rec = Rec(built: 9)
proc access(): int =
  var r = default(Rec)
  r.read = 7
  result = r.read
proc constructRef(): int =
  let n = Node(boxed: 8)
  result = n.boxed

proc useFields() =
  const
    cbuilt = construct()
    cread = access()
    cboxed = constructRef()
  echo cbuilt.built, " ", cread, " ", cboxed

useFields()
echo unrelated(1, 2, 3)
